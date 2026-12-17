-- | The evidence job: is the delivery report worth a review? It reads the
-- start and the code checks, calls the model pass that maps each
-- criterion to the report lines that hold its evidence, and decides every
-- checklist item. When the evidence falls short in an ordinary review,
-- the review stops here and posts what is missing.
module Dfreview.Job.Evidence (evidenceJob) where

import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Dfreview.Agent.EvidencePass (runEvidencePass)
import Dfreview.Agent.Model (modelFromEnv)
import Dfreview.Agent.Pass (Budget (..))
import Dfreview.Artifact (Name (..), writeOutput)
import Dfreview.Checks.Paths (isReadme)
import Dfreview.Config (ThirdParties, loadThirdParties)
import Dfreview.Config.Limits (Limits (..), ModelLimits (..))
import Dfreview.Evidence.Decide (decideWith)
import Dfreview.Evidence.Signals (Facts (..), factsOf)
import Dfreview.Job.Env (Env (..), readInput, writeResult)
import Dfreview.Types.Artifacts (EvidenceArtifact (..), Spend (..), StaticAnalysisArtifact (..), noSpend)
import Dfreview.Types.Check (Check)
import Dfreview.Types.Evidence (EvidenceMap, missingItems)
import Dfreview.Types.Milestone (Context (..), Target (..))
import Dfreview.Types.Run (Mode (..), RunInfo (..))
import Dfreview.Types.Writes (StartArtifact (..))
import Dfreview.Verify.Sources (Facts (..), liveSources)
import Dfreview.Workspace (openWorkspace, workspaceFiles, workspaceRead)
import System.FilePath ((</>))

-- | Run the evidence check of a run folder and write @evidence.json@.
evidenceJob :: Env -> IO EvidenceArtifact
evidenceJob env = do
  start <- readInput env Start
  checks <- readInput env Checks
  let context = checksContext checks
      everyCheck = checksChecks checks
  let checklist = checksChecklist checks
  thirdParties <- loadThirdParties (envRoot env)
  (maybeMap, aiSkipped, spend) <- theMap env start (reviewFacts thirdParties context everyCheck)
  (readmes, unread) <- readReadmes env context
  let facts = (factsOf context everyCheck){factsReadmes = readmes, factsUnreadReadmes = unread, factsMap = maybeMap}
      complete = decideWith checklist facts
      stop = not (null (missingItems complete)) && ordinary (startRun start)
      artifact =
        EvidenceArtifact
          { evidenceCompleteness = complete
          , evidenceMap = maybeMap
          , evidenceStop = stop
          , evidenceAiSkipped = aiSkipped
          , evidenceSpend = spend
          }
  _ <- writeResult env Evidence artifact
  writeOutput "stop" (if stop then "true" else "false")
  pure artifact

-- | Whether the run is an ordinary review that no listed reviewer forced.
ordinary :: RunInfo -> Bool
ordinary run = runMode run == Review && not (runForce run)

-- | The model's map of the criteria to the report lines that hold their
-- evidence. Without a model, or without a report and criteria to map, the
-- code decides alone.
theMap :: Env -> StartArtifact -> Dfreview.Verify.Sources.Facts -> IO (Maybe EvidenceMap, Maybe Text, Spend)
theMap env start facts = do
  model <- modelFromEnv (envRoot env) (envLimits env)
  case model of
    Left why -> pure (Nothing, Just why, noSpend)
    Right model' -> do
      sources <- liveSources (envGitHub env) (envHttp env) (envDir env) facts
      (evidenceMap', passCost) <-
        runEvidencePass
          (envRoot env)
          (envLimits env)
          model'
          Budget{budgetUsd = modelUsdPerReview (limitsModel (envLimits env)), budgetDeadline = startDeadline start}
          (envDir env </> "evidence.transcript.jsonl")
          sources
          facts
      pure (Just evidenceMap', Nothing, Spend{spendPasses = [passCost]})

-- | What the review already knows, which the model's claims may point into.
reviewFacts :: ThirdParties -> Context -> [Check] -> Dfreview.Verify.Sources.Facts
reviewFacts thirdParties context everyCheck =
  Dfreview.Verify.Sources.Facts
    { factsContext = context
    , factsChecks = everyCheck
    , factsRuns = []
    , factsThirdParties = thirdParties
    }

-- | Each delivered repository's README, read from the workspace the checks
-- job unpacked, and the repositories whose README could not be read: the
-- repository was not unpacked, or its README is not a text file of at
-- most 1 MB. A repository with no README is in neither.
readReadmes :: Env -> Context -> IO (Map Text Text, [Text])
readReadmes env context = do
  workspace <- openWorkspace (envHttp env) (envDir env </> "workspace") (contextTargets context)
  entries <- concat <$> mapM (readmeOf workspace) (contextTargets context)
  pure (Map.fromList [(repo, body) | (repo, Just body) <- entries], [repo | (repo, Nothing) <- entries])
  where
    readmeOf workspace target = case find isReadme <$> workspaceFiles workspace (targetRepo target) of
      Nothing -> pure [(targetRepo target, Nothing)]
      Just Nothing -> pure []
      Just (Just path) -> do
        text <- workspaceRead workspace (targetRepo target) path
        pure [(targetRepo target, text)]
