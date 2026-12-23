-- | The model pass of the evidence check: for each criterion of the
-- milestone, where the delivery report gives its evidence. The pass reads
-- the report and the code checks, records claims for the lines it cites
-- and maps each item with @set_evidence@; the map counts as finished only
-- when the pass ended by its own @finish@ and no limit stopped it.
module Dfreview.Agent.EvidencePass (runEvidencePass, evidenceTools) where

import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Budget (capsFor)
import Dfreview.Agent.Instructions (instructionsOf)
import Dfreview.Agent.Loop (runPass)
import Dfreview.Agent.Model (Model)
import Dfreview.Agent.Pass (Budget (..), Pass (..), PassResult (..), Tool (..))
import Dfreview.Agent.State (AgentState (..), emptyState)
import Dfreview.Agent.Tools.Decide (finishMapTool, recordClaimTool, setEvidenceTool)
import Dfreview.Agent.Tools.Read (codeChecksTool, readMilestoneTool, readPageTool, readReportTool)
import Dfreview.Config (Root)
import Dfreview.Config.Limits (Limits, PassCaps (..))
import Dfreview.Types.Artifacts (PassCost (..))
import Dfreview.Types.Evidence (EvidenceMap (..))
import Dfreview.Types.Milestone (Context (..), Criterion (..), IssueRef (..), Spec (..), SpecSource (..))
import Dfreview.Verify.Sources (Facts (..), Sources)

-- | The model pass of the evidence check: for each criterion, where the
-- report gives its evidence. The pass's conversation is written to the
-- named file.
runEvidencePass :: Root -> Limits -> Model -> Budget -> FilePath -> Sources -> Facts -> IO (EvidenceMap, PassCost)
runEvidencePass root limits model budget transcript sources facts = do
  prompt <- instructionsOf root "completeness"
  caps <- capsFor limits "evidence"
  let state0 = emptyState sources facts False
      items = specCriteria (specsOf facts)
      pass =
        Pass
          { passName = "evidence"
          , passSystem = [prompt]
          , passFirstMessage = firstMessage facts items
          , passEffort = "medium"
          , passTools = evidenceTools
          , passCaps = caps
          , passFinished = agentFinished
          , passReopen = \state -> state{agentFinished = False}
          , passLimitNote = "Tool call limit reached. Set the status of the remaining items from what you have, then call finish."
          , passTranscript = Just transcript
          }
  result <- runPass model budget pass state0
  let state = resultState result
      -- a map made after reads were refused is not a finished one
      stopped = case resultStopped result of
        Nothing | resultToolLimit result -> Just ("tool call limit (" <> T.pack (show (capToolCalls caps)) <> ")")
        other -> other
      cost = resultCostUsd result
  pure
    ( EvidenceMap
        { evidenceMapFinished = agentFinished state && isNothing stopped
        , evidenceMapMappings = reverse (agentMappings state)
        , evidenceMapClaims = Map.elems (agentClaims state)
        }
    , PassCost
        { passCostName = "evidence"
        , passCostUsd = cost
        , passCostTurns = resultTurns result
        , passCostStopped = stopped
        }
    )

specsOf :: Facts -> Spec
specsOf = contextSpec . factsContext

-- | The pass's first message: the items to map and where their evidence is looked for.
firstMessage :: Facts -> [Criterion] -> Text
firstMessage facts items =
  T.unlines
    ( [ "Milestone issue #" <> T.pack (show (issueNumberOf facts)) <> ": " <> issueTitleOf facts <> "."
      , "Items to map: " <> T.intercalate ", " (map criterionId items) <> "."
      ]
        <> [ "The criteria come from " <> sourceOf (specsOf facts) <> "."
           | not (null items)
           ]
        <> ["Start with read_report and get_code_checks."]
    )
  where
    issueNumberOf = issueRefNumber . contextIssue . factsContext
    issueTitleOf = issueRefTitle . contextIssue . factsContext

-- | Where the criteria come from, as the first message names it.
sourceOf :: Spec -> Text
sourceOf spec = case specSource spec of
  FromProposal -> "the approved proposal"
  FromIssue why -> "the issue body, because " <> why

-- The tools ------------------------------------------------------------

-- | The tools of the evidence pass: the reads, the claims, the map and
-- its finish. All but the last two are the investigate pass's own, so code
-- opens and checks every claim the same way in both.
evidenceTools :: [Tool AgentState]
evidenceTools = [readMilestoneTool, readReportTool, codeChecksTool, readPageTool, recordClaimTool, setEvidenceTool, finishMapTool]
