-- | The job that runs the first model pass: it reads the start, the code
-- checks and the evidence check, builds the facts and the sources the
-- tools read, and runs the investigate pass with the budget the review has
-- left. It writes @investigate.json@ and the @queued.json@ the test host
-- reads.
module Dfreview.Job.Investigate (investigateJob) where

import Data.Map.Strict qualified as Map
import Dfreview.Agent.Budget (budgetFor, capsFor, spendAfter)
import Dfreview.Agent.Model (modelFromEnv)
import Dfreview.Agent.Pass (PassResult (..))
import Dfreview.Agent.Passes (investigatePass)
import Dfreview.Agent.State (AgentState (..), emptyState)
import Dfreview.Artifact (Name (..))
import Dfreview.Config (loadThirdParties)
import Dfreview.Job.Env (Env (..), passSources, readInput, writeResult)
import Dfreview.Types.Artifacts
  ( EvidenceArtifact (..)
  , InvestigateArtifact (..)
  , StaticAnalysisArtifact (..)
  )
import Dfreview.Types.Writes (StartArtifact (..))
import Dfreview.Verify.Sources (Facts (..))
import System.FilePath ((</>))

-- | The first model pass: draft verdicts, and the runs the model asks for.
-- A milestone with no criteria has nothing to judge, so its artifact is
-- written with no verdict and the model is not asked.
investigateJob :: Env -> IO InvestigateArtifact
investigateJob env = do
  start <- readInput env Start
  checks <- readInput env Checks
  evidence <- readInput env Evidence
  let spend = evidenceSpend evidence
  modelOr <- modelFromEnv (envRoot env) (envLimits env)
  case modelOr of
    Left why -> writeSkipped spend why
    Right model -> do
      caps <- capsFor (envLimits env) "investigate"
      facts <- factsOf env checks
      sources <- passSources env start facts
      let budget = budgetFor (envLimits env) (startDeadline start) spend
          state0 = emptyState sources facts True
      made <- investigatePass (envRoot env) model budget caps (envDir env </> "investigate.transcript.jsonl") (evidenceMap evidence) state0
      let state = maybe state0 resultState made
          artifact =
            InvestigateArtifact
              { investigateVerdicts = Map.elems (agentVerdicts state)
              , investigateClaims = Map.elems (agentClaims state)
              , investigateQueued = agentQueued state
              , investigateSteps = agentSteps state
              , investigateAiSkipped = Nothing
              , investigateSpend = spendAfter "investigate" made spend
              }
      _ <- writeResult env Investigate artifact
      _ <- writeResult env Queued (agentQueued state)
      pure artifact
  where
    -- Without a model the job still writes its files: the jobs after it
    -- read them, and the comment says why the AI review did not run.
    writeSkipped spend why = do
      let artifact =
            InvestigateArtifact
              { investigateVerdicts = []
              , investigateClaims = []
              , investigateQueued = []
              , investigateSteps = Map.empty
              , investigateAiSkipped = Just why
              , investigateSpend = spend
              }
      _ <- writeResult env Investigate artifact
      _ <- writeResult env Queued (investigateQueued artifact)
      pure artifact

-- | What the review already knows: the context, the checks, no runs yet.
factsOf :: Env -> StaticAnalysisArtifact -> IO Facts
factsOf env checks = do
  thirdParties <- loadThirdParties (envRoot env)
  pure
    Facts
      { factsContext = checksContext checks
      , factsChecks = checksChecks checks
      , factsRuns = []
      , factsThirdParties = thirdParties
      }
