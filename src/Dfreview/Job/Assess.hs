-- | The job that reads the runs and tries to break each verdict: it reads
-- the start, the code checks, the investigate artifact and, when there is
-- one, the test host's signed result; it runs the runs pass when a run was
-- asked for or has a record, then the refute pass, and writes
-- @assess.json@ from the pure 'finishAssessment', or with the reason alone
-- when the AI review gave no verdict.
module Dfreview.Job.Assess (assessJob, tooLate, withoutVerdict, stoppedEarly) where

import Data.Foldable (asum, for_)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, getCurrentTime)
import Dfreview.Agent.Budget (budgetFor, capsFor, passCostOf)
import Dfreview.Agent.Model (Model (..), modelFromEnv)
import Dfreview.Agent.Pass (PassResult (..))
import Dfreview.Agent.Passes (finishAssessment, refutePass, runsPass)
import Dfreview.Agent.State (AgentState (..), emptyState)
import Dfreview.Artifact (Name (..))
import Dfreview.Config (loadHostKeys, loadThirdParties)
import Dfreview.Job.Env (Env (..), passSources, readInput, readOptionalInput, unsignedAllowed, writeResult)
import Dfreview.Job.Sandbox (planOf)
import Dfreview.Sandbox.Signing (acceptResult)
import Dfreview.Types.Artifacts
  ( AssessArtifact (..)
  , InvestigateArtifact (..)
  , PassCost (..)
  , Spend (..)
  , StaticAnalysisArtifact (..)
  , addPass
  , judgingPasses
  )
import Dfreview.Types.Claim (VerifiedClaim (..))
import Dfreview.Types.Milestone (Criterion (..), Spec (..), contextSpec)
import Dfreview.Types.Run (RunInfo (..))
import Dfreview.Types.Sandbox (RunRecord (..), SandboxResult (..))
import Dfreview.Types.Verdict (ItemVerdict (..))
import Dfreview.Types.Writes (StartArtifact (..))
import Dfreview.Verify.Sources (Facts (..))
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- | The passes that read the runs and try to disprove each verdict.
assessJob :: Env -> Bool -> IO AssessArtifact
assessJob env allowUnsigned = do
  start <- readInput env Start
  checks <- readInput env Checks
  investigate <- readInput env Investigate
  let spend = investigateSpend investigate
  -- The test host's result, signed for this review's plan; an unsigned one
  -- only where a run outside GitHub Actions allows it.
  signed <- readOptionalInput env Sandbox
  hostKeys <- loadHostKeys (envRoot env)
  allowed <- unsignedAllowed allowUnsigned
  let queued = investigateQueued investigate
      plan = planOf start checks queued
      accepted = maybe (Left "The test host gave no result.") (acceptResult hostKeys allowed plan) signed
      sandboxNote = either Just (const Nothing) accepted
      runs = either (const []) resultRuns accepted
  modelOr <- modelFromEnv (envRoot env) (envLimits env)
  case modelOr of
    Left why -> writeSkipped spend sandboxNote why
    Right model -> do
      attempt <- fmap T.pack <$> lookupEnv "GITHUB_RUN_ATTEMPT"
      late <- tooLate start attempt <$> getCurrentTime
      for_ late (fail . T.unpack)
      runsCaps <- capsFor (envLimits env) "runs"
      refuteCaps <- capsFor (envLimits env) "refute"
      facts <- factsOf env checks runs
      sources <- passSources env start facts
      let state0 =
            (emptyState sources facts False)
              { agentClaims = Map.fromList [(claimId c, c) | c <- investigateClaims investigate]
              , agentVerdicts = Map.fromList [(verdictItem v, v) | v <- investigateVerdicts investigate]
              }
          deadline = startDeadline start
          transcript = envDir env </> "assess.transcript.jsonl"
      -- The runs pass only when a run was asked for or has a record; the refute pass always.
      runsResult <- runsPass (envRoot env) model (budgetFor (envLimits env) deadline spend) runsCaps transcript queued state0
      let afterRuns = maybe state0 resultState runsResult
          spendAfterRuns = maybe spend (\result -> addPass (passCostOf "runs" result) spend) runsResult
      refute <- refutePass (envRoot env) model (budgetFor (envLimits env) deadline spendAfterRuns) refuteCaps transcript queued afterRuns
      let afterRefute = maybe afterRuns resultState refute
          spendAfterRefute = maybe spendAfterRuns (\result -> addPass (passCostOf "refute" result) spendAfterRuns) refute
          verdicts = agentVerdicts afterRefute
          artifact =
            AssessArtifact
              { assessAssessment =
                  Just (finishAssessment (criteriaOf checks) (agentClaims afterRefute) verdicts (modelId model) (stoppedEarly spendAfterRefute))
              , assessAiSkipped = Nothing
              , assessSandboxRefused = sandboxNote
              , assessSpend = spendAfterRefute
              }
      case withoutVerdict spendAfterRefute (Map.elems verdicts) of
        Just why -> writeSkipped spendAfterRefute sandboxNote why
        Nothing -> written artifact
  where
    writeSkipped spend note why = do
      hPutStrLn stderr ("dfreview: the AI review gave no verdict (" <> T.unpack why <> ")")
      written
        AssessArtifact
          { assessAssessment = Nothing
          , assessAiSkipped = Just why
          , assessSandboxRefused = note
          , assessSpend = spend
          }
    written artifact = artifact <$ writeResult env Assess artifact

-- | Why these passes make no verdicts, when GitHub runs their job again, in
-- the given attempt, after the review's time. Each would stop before its
-- first turn, and a review without a verdict would replace the posted one.
tooLate :: StartArtifact -> Maybe Text -> UTCTime -> Maybe Text
tooLate start attempt now
  | ranAgain && now > startDeadline start = Just "The time of this review is over. `/verify` starts a new one."
  | otherwise = Nothing
  where
    ranAgain = maybe False (/= T.pack (show (runAttempt (startRun start)))) attempt

-- | Why the AI review gave no verdict, when it was stopped before the refute
-- pass had tried to disprove one, as when the API refuses the key. An
-- assessment would call every criterion Can't verify, as if the delivery
-- could not be checked.
withoutVerdict :: Spend -> [ItemVerdict] -> Maybe Text
withoutVerdict spend verdicts
  | any (isJust . verdictRefutation) verdicts = Nothing
  | otherwise = stoppedEarly spend

-- | Why the AI review stopped early, when a pass that judges the criteria
-- did: the first stop of them, in the order they ran.
stoppedEarly :: Spend -> Maybe Text
stoppedEarly = asum . map passCostStopped . judgingPasses

-- | What the passes read: the context, the checks and the runs that happened.
factsOf :: Env -> StaticAnalysisArtifact -> [RunRecord] -> IO Facts
factsOf env checks runs = do
  thirdParties <- loadThirdParties (envRoot env)
  pure
    Facts
      { factsContext = checksContext checks
      , factsChecks = checksChecks checks
      , factsRuns = runs
      , factsThirdParties = thirdParties
      }

criteriaOf :: StaticAnalysisArtifact -> [Dfreview.Types.Milestone.Criterion]
criteriaOf checks = specCriteria (contextSpec (checksContext checks))
