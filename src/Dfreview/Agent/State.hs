-- | What the tools of a pass share and thread between turns: the claims
-- code accepted, the verdicts the model set, the evidence map, the asks
-- and those dropped, the runs the model asked for, and whether the pass is
-- done or its next finish ends it.
module Dfreview.Agent.State
  ( AgentState (..)
  , emptyState
  , takeOver
  , setEvidence
  , dropAsk
  , setVerdict
  , confirmVerdict
  , reviseVerdict
  , addAddresses
  , addQuotedPages
  , queueRun
  , sameRun
  , nextRunId
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Dfreview.Evidence.Decide (Ask)
import Dfreview.Types.Claim (ClaimInput, VerifiedClaim (..), quotedPage)
import Dfreview.Types.Evidence (DroppedAsk (..), Mapping (..))
import Dfreview.Types.Sandbox (QueuedRun (..), queuedIdOf)
import Dfreview.Types.Verdict (ItemVerdict (..), Refutation (..))
import Dfreview.Verify.Sources (Facts, Sources)

-- | The state the tools share. The pass threads it; the loop never reads it.
data AgentState = AgentState
  { agentSources :: Sources
  , agentFacts :: Facts
  , agentClaims :: Map Text VerifiedClaim
  , agentVerdicts :: Map Text ItemVerdict
  , agentMappings :: [Mapping]
  , agentAsks :: [Ask]
  -- ^ What the review would ask the team to add, which the evidence pass may drop.
  , agentDropped :: [DroppedAsk]
  -- ^ Those that the pass dropped, each with why and the claims that show it.
  , agentQueued :: [QueuedRun]
  , agentSteps :: Map Text ClaimInput
  -- ^ The line of the team's that each queued run follows, by the run's id.
  , agentSearches :: Int
  -- ^ How many searches the passes that share this state have made. A
  -- NOT_VERIFIABLE claim recorded with this state may cite only their ids.
  , agentFinished :: Bool
  , agentFinishEnds :: Bool
  -- ^ Whether the next finish ends the first pass even while no verdict
  -- cites some of its claims: it was told of them once, or is at a limit.
  , agentRunsOpen :: Bool
  -- ^ Whether the test environment still takes runs; False once its
  -- session has closed or its result is in.
  , agentAddresses :: Set Text
  -- ^ The addresses that the pages and the delivered files read so far give,
  -- which the model may open next.
  }

-- | The state a pass starts from: no claims, verdicts, evidence or runs
-- yet. The flag says whether the pass may still ask for runs.
emptyState :: Sources -> Facts -> Bool -> AgentState
emptyState sources facts runsOpen =
  AgentState
    { agentSources = sources
    , agentFacts = facts
    , agentClaims = Map.empty
    , agentVerdicts = Map.empty
    , agentMappings = []
    , agentAsks = []
    , agentDropped = []
    , agentQueued = []
    , agentSteps = Map.empty
    , agentSearches = 0
    , agentFinished = False
    , agentFinishEnds = False
    , agentRunsOpen = runsOpen
    , agentAddresses = Set.empty
    }

-- | Start from the claims and the verdicts of an earlier pass, and let the
-- pages that its claims quote be opened ('addQuotedPages').
takeOver :: [VerifiedClaim] -> [ItemVerdict] -> AgentState -> AgentState
takeOver claims verdicts state =
  addQuotedPages
    claims
    state
      { agentClaims = Map.fromList [(claimId claim, claim) | claim <- claims]
      , agentVerdicts = Map.fromList [(verdictItem verdict, verdict) | verdict <- verdicts]
      }

-- | Record one item's mapping; a second answer for the item replaces the first.
setEvidence :: Text -> Mapping -> AgentState -> AgentState
setEvidence item mapping state =
  state{agentMappings = mapping : filter ((/= item) . mappingItem) (agentMappings state)}

-- | Record a dropped ask; a second answer for the item replaces the first.
dropAsk :: DroppedAsk -> AgentState -> AgentState
dropAsk dropped state =
  state{agentDropped = dropped : filter ((/= droppedItem dropped) . droppedItem) (agentDropped state)}

-- | Record the addresses that a page or a delivered file gives.
addAddresses :: [Text] -> AgentState -> AgentState
addAddresses addresses state =
  state{agentAddresses = agentAddresses state <> Set.fromList addresses}

-- | Record the pages that the claims of an earlier pass quote, since that pass
-- can have reached one by a link or by a delivered file.
addQuotedPages :: [VerifiedClaim] -> AgentState -> AgentState
addQuotedPages = addAddresses . mapMaybe (quotedPage . claimInput)

-- | Record a verdict.
setVerdict :: ItemVerdict -> AgentState -> AgentState
setVerdict verdict state =
  state{agentVerdicts = Map.insert (verdictItem verdict) verdict (agentVerdicts state)}

-- | The second pass looked at the verdict and it stands.
confirmVerdict :: Text -> AgentState -> AgentState
confirmVerdict item state =
  state
    { agentVerdicts =
        Map.adjust (\v -> v{verdictRefutation = Just Confirmed}) item (agentVerdicts state)
    }

-- | The second pass replaced the verdict; the text says what broke the old one.
reviseVerdict :: Text -> Text -> ItemVerdict -> AgentState -> AgentState
reviseVerdict item why verdict state =
  setVerdict verdict{verdictRefutation = Just (Revised why)} state{agentVerdicts = Map.delete item (agentVerdicts state)}

-- | Add a run the model asked for, with the line its step cites, if it
-- cites one; a run with the id of a queued one takes its place. The tool
-- checks first that runs are still taken and that the review has not used
-- all of them.
queueRun :: QueuedRun -> Maybe ClaimInput -> AgentState -> AgentState
queueRun run@QueuedRun{queuedId = ident} step state =
  state
    { agentQueued = before <> [run] <> drop 1 after
    , agentSteps = maybe id (Map.insert ident) step (agentSteps state)
    }
  where
    (before, after) = break ((== ident) . queuedId) (agentQueued state)

-- | Whether two runs are the same but for their ids and the variables they
-- set.
sameRun :: QueuedRun -> QueuedRun -> Bool
sameRun run other = run == other{queuedId = queuedId run, queuedEnv = queuedEnv run}

-- | The id of the next run the model may ask for: @a1@, @a2@, ...
nextRunId :: [QueuedRun] -> Text
nextRunId queued = queuedIdOf (length queued + 1)
