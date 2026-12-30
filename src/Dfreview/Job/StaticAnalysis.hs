-- | The static analysis job: everything the review decides without a
-- model. It sequences three independent steps — requirements collection,
-- gates, and checks — and assembles their results into @checks.json@.
module Dfreview.Job.StaticAnalysis (staticAnalysisJob) where

import Control.Monad (void)
import Data.Text (Text)
import Dfreview.Artifact (Name (..), writeOutput)
import Dfreview.Board (BoardRead)
import Dfreview.Config.Limits (limitsReads)
import Dfreview.Job.Checks (ChecksInput (..), ChecksOutput (..), collectChecks)
import Dfreview.Job.Env (Env (..), readInput, readOptionalInput, writeResult)
import Dfreview.Job.Gates (GatesInput (..), collectGates)
import Dfreview.Job.RequirementsCollection (CollectedRequirements (..), collectRequirements)
import Dfreview.Types.Artifacts (StaticAnalysisArtifact (..))
import Dfreview.Types.Milestone (contextDelivery)
import Dfreview.Types.Run (RunInfo (..), Trigger (..))
import Dfreview.Types.State (BotState (..))
import Dfreview.Types.Writes (StartArtifact (..))

-- | Run requirements collection, gates, and checks in order, then write
-- @checks.json@ and the workflow outputs. The three steps are independent
-- of each other; this function sequences them and assembles their results.
staticAnalysisJob :: Env -> IO StaticAnalysisArtifact
staticAnalysisJob env = do
  start <- readInput env Start
  board <- readOptionalInput env Board
  reqs <- collectRequirements env start
  (gates, gateNotes) <- collectGates (gatesInputOf env start board reqs)
  checksOut <- collectChecks (checksInputOf env start reqs)
  let notes = reqsNotes reqs <> gateNotes <> coNotes checksOut
      artifact =
        StaticAnalysisArtifact
          { checksContext = coContext checksOut
          , checksUnlinked = reqsUnlinked reqs
          , checksUnlinkedCommenters = reqsUnlinkedCommenters reqs
          , checksBareComments = reqsBareComments reqs
          , checksChecklist = reqsChecklist reqs
          , checksChecks = coChecks checksOut
          , checksGates = gates
          , checksNotes = notes
          , checksUnread = coUnread checksOut
          , checksReportHash = reqsHash reqs
          , checksUnchanged = isUnchanged start (reqsHash reqs)
          }
  writeOutputs env artifact
  pure artifact

-- | Whether a daily run that was not forced finds the report as the posted
-- review read it. A hash that is not known is never equal.
isUnchanged :: StartArtifact -> Text -> Bool
isUnchanged StartArtifact{startRun = RunInfo{runTrigger, runForce}, startState} hash =
  runTrigger == ByDaily
    && not runForce
    && stateReportHash startState == Just hash

-- | Write @checks.json@ and the two outputs the workflow reads: whether
-- the report was found, and whether the run found nothing changed.
writeOutputs :: Env -> StaticAnalysisArtifact -> IO ()
writeOutputs env artifact = do
  void $ writeResult env Checks artifact
  writeOutput "no_report" (if null (contextDelivery (checksContext artifact)) then "true" else "false")
  writeOutput "unchanged" (if checksUnchanged artifact then "true" else "false")

-- | Assemble the input for the gates step from the environment, the start
-- artifact, the board when the writer read it, and the collected
-- requirements.
gatesInputOf :: Env -> StartArtifact -> Maybe BoardRead -> CollectedRequirements -> GatesInput
gatesInputOf env start board reqs =
  GatesInput
    { giRoot = envRoot env
    , giGitHub = envGitHub env
    , giStart = start
    , giIssue = reqsIssue reqs
    , giBoard = board
    , giComments = reqsAllComments reqs
    , giSpec = reqsSpec reqs
    , giReports = reqsGateReports reqs
    }

-- | Assemble the input for the checks step from the environment, the start
-- artifact, and the collected requirements.
checksInputOf :: Env -> StartArtifact -> CollectedRequirements -> ChecksInput
checksInputOf env start reqs =
  ChecksInput
    { ciRoot = envRoot env
    , ciLimits = limitsReads (envLimits env)
    , ciGitHub = envGitHub env
    , ciHttp = envHttp env
    , ciDir = envDir env
    , ciGrantees = reqsGrantees reqs
    , ciIssueRef = reqsIssueRef reqs
    , ciSpec = reqsSpec reqs
    , ciReports = reqsReports reqs
    , ciUnlinked = reqsUnlinked reqs
    , ciLaterComments = reqsLaterComments reqs
    , ciEarlierComments = reqsEarlierComments reqs
    , ciOthers = reqsOthers reqs
    , ciRepos = reqsRepos reqs
    , ciReposPastLimit = reqsReposPastLimit reqs
    , ciReportAt = reqsReportAt reqs
    , ciReportLinks = reqsReportLinks reqs
    , ciReportText = reqsReportText reqs
    , ciAsOf = startAsOf start
    }
