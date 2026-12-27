-- | What the tools of a pass share and thread between turns: the claims
-- code accepted, the verdicts the model set, the evidence map, the asks
-- and those dropped, the runs the model asked for, and whether the pass is
-- done or its next finish ends it.
module Dfreview.Agent.State
  ( AgentState (..)
  , emptyState
  , setEvidence
  , dropAsk
  , setVerdict
  , confirmVerdict
  , reviseVerdict
  , queueRun
  , nextRunId
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Dfreview.Evidence.Decide (Ask)
import Dfreview.Types.Claim (ClaimInput, VerifiedClaim)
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
  -- ^ Those that the pass dropped, each with the claims that show why.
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
  , agentPageLinks :: Set Text
  -- ^ Addresses that appear in the pages read so far, which the model may
  -- open next.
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
    , agentPageLinks = Set.empty
    }

-- | Record one item's mapping; a second answer for the item replaces the first.
setEvidence :: Text -> Mapping -> AgentState -> AgentState
setEvidence item mapping state =
  state{agentMappings = mapping : filter ((/= item) . mappingItem) (agentMappings state)}

-- | Record a dropped ask; a second answer for the item replaces the first.
dropAsk :: DroppedAsk -> AgentState -> AgentState
dropAsk dropped state =
  state{agentDropped = dropped : filter ((/= droppedItem dropped) . droppedItem) (agentDropped state)}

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
-- cites one. The tool checks first that runs are still taken and that the
-- review has not used all of them.
queueRun :: QueuedRun -> Maybe ClaimInput -> AgentState -> AgentState
queueRun run step state =
  state
    { agentQueued = agentQueued state <> [run]
    , agentSteps = maybe id (Map.insert (queuedId run)) step (agentSteps state)
    }

-- | The id of the next run the model may ask for: @a1@, @a2@, ...
nextRunId :: [QueuedRun] -> Text
nextRunId queued = queuedIdOf (length queued + 1)
