-- | The model pass of the evidence check: for each criterion of the
-- milestone, where the delivery report gives its evidence. The pass reads
-- the report and the code checks, records claims for the lines it cites
-- and maps each item with @set_evidence@; the map counts as finished only
-- when the pass ended by its own @finish@ and no limit stopped it. It also
-- looks once more at what code would ask the team to add, and drops with
-- @drop_ask@ what the report need not add.
module Dfreview.Agent.EvidencePass (runEvidencePass, firstMessage, evidenceTools) where

import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Budget (capsFor)
import Dfreview.Agent.Instructions (instructionsOf)
import Dfreview.Agent.Loop (runPass)
import Dfreview.Agent.Model (Model)
import Dfreview.Agent.Pass (Budget (..), Pass (..), PassResult (..), Tool (..))
import Dfreview.Agent.Passes (sourceOf)
import Dfreview.Agent.State (AgentState (..))
import Dfreview.Agent.Tools.Common (block, checksOrigin, issueHeader)
import Dfreview.Agent.Tools.Decide (dropAskTool, finishMapTool, recordClaimTool, setEvidenceTool)
import Dfreview.Agent.Tools.Read (codeChecksTool, readMilestoneTool, readPageTool, readReportTool)
import Dfreview.Config (Root)
import Dfreview.Config.Limits (Limits, PassCaps (..))
import Dfreview.Evidence.Checklist (ChecklistItem (..))
import Dfreview.Evidence.Decide (Ask (..))
import Dfreview.Markdown (withoutEndMarks)
import Dfreview.Types.Artifacts (PassCost (..))
import Dfreview.Types.Evidence (EvidenceMap (..))
import Dfreview.Types.Milestone (Context (..), Criterion (..), Spec (..))
import Dfreview.Verify.Sources (Facts (..))

-- | The model pass of the evidence check: for each criterion, where the
-- report gives its evidence, from a state that holds the asks to look at.
-- The pass's conversation is written to the named file.
runEvidencePass :: Root -> Limits -> Model -> Budget -> FilePath -> AgentState -> IO (EvidenceMap, PassCost)
runEvidencePass root limits model budget transcript state0 = do
  prompt <- instructionsOf root "completeness"
  caps <- capsFor limits "evidence"
  let pass =
        Pass
          { passName = "evidence"
          , passSystem = [prompt]
          , passFirstMessage = firstMessage (agentFacts state0) (agentAsks state0)
          , passEffort = "medium"
          , passTools = evidenceTools
          , passCaps = caps
          , passFinished = agentFinished
          , passReopen = \state -> state{agentFinished = False}
          , -- its finish stays refused at a limit while a criterion has no status
            passAtLimit = id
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
        , evidenceMapDropped = reverse (agentDropped state)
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

-- | The pass's first message: the items to map, where their evidence is
-- looked for, and the asks to look at once more.
firstMessage :: Facts -> [Ask] -> Text
firstMessage facts asks =
  T.unlines
    ( [ issueHeader (contextIssue (factsContext facts))
      , "Items to map: " <> T.intercalate ", " (map criterionId items) <> "."
      ]
        <> [ "The criteria come from " <> sourceOf (specsOf facts) <> "."
           | not (null items)
           ]
        <> [ "Asks to look at once more:\n" <> block checksOrigin (T.intercalate "\n" (map askLine asks))
           | not (null asks)
           ]
        <> ["Start with read_report and get_code_checks."]
    )
  where
    items = specCriteria (specsOf facts)

-- | One ask: the checklist's item, when it is asked and what it asks for,
-- why code found it missing, and what is no miss of it.
askLine :: Ask -> Text
askLine ask =
  T.intercalate ". " $
    [ itemId item <> " " <> itemTitle item
    , "Asked when " <> itemWhen item
    , "Ask: " <> withoutEndMarks (itemAsk item)
    ]
      <> ["Missing because " <> withoutEndMarks why | Just why <- [askWhy ask]]
      <> ["Not missing if: " <> exception | exception <- itemNotMissingIf item]
  where
    item = askItem ask

-- The tools ------------------------------------------------------------

-- | The tools of the evidence pass: the reads, the claims, the map and
-- its finish. All but the last three are the investigate pass's own, so code
-- opens and checks every claim the same way in both.
evidenceTools :: [Tool AgentState]
evidenceTools = [readMilestoneTool, readReportTool, codeChecksTool, readPageTool, recordClaimTool, setEvidenceTool, dropAskTool, finishMapTool]
