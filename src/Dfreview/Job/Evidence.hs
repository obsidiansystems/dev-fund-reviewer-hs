-- | The evidence job: is the delivery report worth a review? It reads the
-- start and the code checks, calls the model pass that maps each
-- criterion to the report lines that hold its evidence and looks once more
-- at what code alone would ask the team to add, and decides every
-- checklist item. When the evidence falls short in an ordinary review,
-- the review stops here and posts what is missing.
module Dfreview.Job.Evidence (evidenceJob) where

import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Dfreview.Agent.EvidencePass (runEvidencePass)
import Dfreview.Agent.Model (Model (..), modelFromEnv)
import Dfreview.Agent.Pass (Budget (..))
import Dfreview.Agent.State (AgentState (..), emptyState)
import Dfreview.Artifact (Name (..), writeOutput)
import Dfreview.Checks.Paths (isReadme)
import Dfreview.Config (ThirdParties, loadThirdParties)
import Dfreview.Config.Limits (Limits (..), ModelLimits (..))
import Dfreview.Evidence.Decide (Ask, asksOf, decideWith, stopsReview)
import Dfreview.Evidence.Signals (Facts (..), factsOf)
import Dfreview.Job.Env (Env (..), passSources, readInput, writeResult)
import Dfreview.Types.Artifacts (EvidenceArtifact (..), PassCost, Spend (..), StaticAnalysisArtifact (..))
import Dfreview.Types.Check (Check)
import Dfreview.Types.Evidence (EvidenceMap)
import Dfreview.Types.Milestone (Context (..), Target (..))
import Dfreview.Types.Writes (StartArtifact (..))
import Dfreview.Verify.Sources (Facts (..))
import Dfreview.Workspace (openWorkspace, workspaceFiles, workspaceRead)
import System.FilePath ((</>))

-- | Run the evidence check of a run folder and write @evidence.json@.
-- Without a model the code decides alone.
evidenceJob :: Env -> IO EvidenceArtifact
evidenceJob env@Env{envRoot = root, envLimits = limits} = do
  start <- readInput env Start
  checks <- readInput env Checks
  let context = checksContext checks
      everyCheck = checksChecks checks
  let checklist = checksChecklist checks
  thirdParties <- loadThirdParties root
  (readmes, unread) <- readReadmes env context
  let byCode = (factsOf context everyCheck){factsReadmes = readmes, factsUnreadReadmes = unread}
      asks = asksOf checklist byCode (decideWith checklist byCode)
  model <- modelFromEnv root limits
  let called = either (const Nothing) Just model
  made <- traverse (theMap env start (reviewFacts thirdParties context everyCheck) asks) called
  let mapped = fst <$> made
      complete = decideWith checklist byCode{factsMap = mapped}
      stop = stopsReview (startRun start) complete
      artifact =
        EvidenceArtifact
          { evidenceCompleteness = complete
          , evidenceMap = mapped
          , evidenceModel = modelId <$> called
          , evidenceStop = stop
          , evidenceAiSkipped = either Just (const Nothing) model
          , evidenceSpend = Spend{spendPasses = map snd (maybeToList made)}
          }
  _ <- writeResult env Evidence artifact
  writeOutput "stop" (if stop then "true" else "false")
  pure artifact

-- | The model's map of the criteria to the report lines that hold their
-- evidence, with the asks that it dropped, and what it cost.
theMap :: Env -> StartArtifact -> Dfreview.Verify.Sources.Facts -> [Ask] -> Model -> IO (EvidenceMap, PassCost)
theMap env@Env{envRoot = root, envLimits = limits} start facts asks model = do
  sources <- passSources env start facts
  runEvidencePass
    root
    limits
    model
    Budget{budgetUsd = modelUsdPerReview (limitsModel limits), budgetDeadline = startDeadline start}
    (envDir env </> "evidence.transcript.jsonl")
    (emptyState sources facts False){agentAsks = asks}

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
