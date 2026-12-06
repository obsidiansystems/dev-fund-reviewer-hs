-- | The model pass of the evidence check: for each criterion of the
-- milestone, where the delivery report gives its evidence. The pass reads
-- the report and the code checks, records claims for the lines it cites
-- and maps each item with @set_evidence@; the map counts as finished only
-- when the pass ended by its own @finish@ and no limit stopped it.
module Dfreview.Agent.EvidencePass (runEvidencePass) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Types (Pair)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Budget (capsFor)
import Dfreview.Agent.Instructions (instructionsOf)
import Dfreview.Agent.Loop (Budget (..), Model (..), Pass (..), PassResult (..), Tool (..), runPass)
import Dfreview.Agent.State (AgentState (..), emptyState)
import Dfreview.Config (Limits, Root)
import Dfreview.Types.Artifacts (PassCost (..))
import Dfreview.Types.Evidence (EvidenceMap (..))
import Dfreview.Types.Milestone (Context (..), Criterion (..), IssueRef (..), Spec (..), SpecSource (..))
import Dfreview.Verify.Sources (Facts (..), Sources)

-- | The model pass of the evidence check: for each criterion, where the report gives its evidence.
runEvidencePass :: Root -> Limits -> Model -> Budget -> Sources -> Facts -> IO (EvidenceMap, PassCost)
runEvidencePass root limits model budget sources facts = do
  prompt <- instructionsOf root "completeness"
  caps <- capsFor limits "evidence"
  let state0 = emptyState sources facts False
      items = specCriteria (specsOf facts)
      pass =
        Pass
          { passName = "evidence"
          , passSystem = [prompt]
          , passFirstMessage = firstMessage facts items
          , passTools = evidenceTools
          , passCaps = caps
          , passFinished = agentFinished
          }
  result <- runPass model budget pass state0
  let state = resultState result
      stopped = resultStopped result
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
specsOf facts = spec' (factsContext facts)
  where
    spec' = contextSpec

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

-- | The tools of the evidence pass: the reads, the claims, the map and finish.
evidenceTools :: [Tool AgentState]
evidenceTools = [readReportTool, codeChecksTool, readPageTool, recordClaimTool, setEvidenceTool, finishTool]

-- | The name a tool answers with, and whether it is a decision.
tool :: Text -> Text -> Value -> Bool -> Tool AgentState
tool name description schema decision =
  Tool
    { toolName = name
    , toolDescription = description
    , toolSchema = schema
    , toolDecision = decision
    , toolRun = \state _ -> pure (state, Null)
    }

readReportTool :: Tool AgentState
readReportTool =
  tool
    "read_report"
    "The milestone items and the delivery report with line numbers, so that a claim can cite them."
    (object_ [])
    False

codeChecksTool :: Tool AgentState
codeChecksTool =
  tool
    "get_code_checks"
    "What the code checks found, each with the finding id a CODE_CHECK claim cites."
    (object_ [])
    False

readPageTool :: Tool AgentState
readPageTool =
  tool
    "read_page"
    "Read a page the delivery report links, when the report points to it for its evidence."
    (object_ ["url" .= ("" :: Text)])
    False

recordClaimTool :: Tool AgentState
recordClaimTool =
  tool
    "record_claim"
    "Record where an item's evidence is: REPORT_TEXT for report lines, URL_TEXT for a quote on a page read in this run, CODE_CHECK for a code check."
    (object_ ["type" .= ("" :: Text)])
    False

setEvidenceTool :: Tool AgentState
setEvidenceTool =
  tool
    "set_evidence"
    "Say where the delivery report gives the evidence for one item."
    (object_ ["item" .= ("" :: Text), "status" .= ("" :: Text), "claims" .= ([] :: [Text])])
    True

finishTool :: Tool AgentState
finishTool = tool "finish" "End this pass, once every item has a status from set_evidence." (object_ []) True

object_ :: [Pair] -> Value
object_ = object
