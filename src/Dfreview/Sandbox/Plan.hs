-- | The plan of a review's runs: one planner per ecosystem, the run of a
-- template the model asked for, and the order the runs go in. Every
-- command is planned here, from the build files at the delivered commit;
-- nothing that reaches a container is taken from the plan's wording.
module Dfreview.Sandbox.Plan
  ( planRepo
  , planQueued
  , planAll
  , cloneCommand
  , restoreConfig
  ) where

import Data.List (find)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Config (TestLimits (..))
import Dfreview.Sandbox.Localnet (Versions, pickVersion)
import Dfreview.Sandbox.Plan.Common (LangPlan (..))
import Dfreview.Sandbox.Plan.Daml (damlPlan)
import Dfreview.Sandbox.Plan.Go (goPlan)
import Dfreview.Sandbox.Plan.Jvm (gradlePlan, mavenPlan, sbtPlan)
import Dfreview.Sandbox.Plan.Node (nodePlan)
import Dfreview.Sandbox.Plan.PyProject (pythonPlan)
import Dfreview.Sandbox.Plan.Rust (rustPlan)
import Dfreview.Sandbox.Project (ProjectFiles, hasFile)
import Dfreview.Sandbox.Shell (shellQuote, validRef, validRepo, validSha)
import Dfreview.Sandbox.Templates (templateCommand)
import Dfreview.Types.Milestone (Target (..))
import Dfreview.Types.Sandbox (PlannedRun (..), QueuedRun (..))
import Dfreview.Json (sha1Hex)

-- | The command that clones exactly the delivered ref, never the default
-- branch, and prints the commit it resolved to, before anything else runs.
cloneCommand :: Text -> Text -> Text
cloneCommand repo ref
  | validSha ref = "exec 2>&1 && git init -q /w/src && cd /w/src && git remote add origin " <> url <> " && git fetch -q --depth 1 origin " <> shellQuote ref <> " && echo \"SHA=$(git rev-parse FETCH_HEAD)\" && git checkout -q FETCH_HEAD"
  | otherwise = "exec 2>&1 && git clone -q --no-checkout --depth 1 --branch " <> shellQuote ref <> " " <> url <> " /w/src && cd /w/src && echo \"SHA=$(git rev-parse HEAD)\" && git checkout -q HEAD"
  where
    url = shellQuote ("https://github.com/" <> repo <> ".git")

-- | The first step of phase 2: the configuration files held out of phase 1
-- go back before the build runs.
restoreConfig :: Text
restoreConfig = "if [ -d /w/held ]; then cp -a /w/held/. /w/src/; fi"

-- | The host groups a fetch reaches: every planner names its own.
sourcesOf :: Text -> [Text]
sourcesOf fetch =
  concat
    [ ["source" | T.isInfixOf "git " fetch]
    , ["npm" | T.isInfixOf "npm " fetch || T.isInfixOf "pnpm" fetch || T.isInfixOf "yarn" fetch]
    , ["rust" | T.isInfixOf "cargo" fetch || T.isInfixOf "rustup" fetch]
    , ["python" | T.isInfixOf "pip" fetch]
    , ["go" | T.isInfixOf "go mod" fetch]
    , ["maven" | T.isInfixOf "mvn" fetch]
    , ["gradle" | T.isInfixOf "gradle" fetch]
    , ["sbt" | T.isInfixOf "sbt" fetch]
    , ["daml" | T.isInfixOf "dpm install" fetch]
    ]

-- | The runs of one target: its first language's plan, then Daml and JVM
-- when the delivery has them too. A repository with no build files runs
-- none, which its result says.
planRepo :: Target -> ProjectFiles -> [PlannedRun]
planRepo target files
  | not (validRepo (targetRepo target)) || not (validRef (targetSha target)) = []
  | otherwise = runs
  where
    clone = cloneCommand (targetRepo target) (targetSha target)
    runs = languagePlans <> extraPlans
    languagePlans = case firstLanguage of
      Just plan -> [one "" plan Nothing]
      Nothing -> []
    firstLanguage
      | hasFile "package.json" files = nodePlan files
      | hasFile "Cargo.toml" files = Just (rustPlan files)
      | hasFile "pyproject.toml" files || hasFile "setup.py" files = Just (pythonPlan files (targetSha target))
      | hasFile "go.mod" files = Just (goPlan files)
      | otherwise = Nothing
    extraPlans =
      [one " (Daml)" (damlPlan files clone "") Nothing | hasFile "daml.yaml" files || hasFile "multi-package.yaml" files]
        <> [ one " (Maven)" (mavenPlan files) Nothing
           | hasFile "pom.xml" files && not (hasFile "build.gradle" files)
           ]
        <> [ one " (Gradle)" (gradlePlan files) Nothing
           | hasFile "build.gradle" files || hasFile "build.gradle.kts" files
           ]
        <> [one " (sbt)" sbtPlan Nothing | hasFile "build.sbt" files]
    one :: Text -> LangPlan -> Maybe Text -> PlannedRun
    one suffix plan localnet =
      PlannedRun
        { plannedId = "repo-" <> T.take 8 (sha1Hex (TE.encodeUtf8 (subjectOf target <> suffix)))
        , plannedRepo = subjectOf target <> suffix
        , plannedSha = targetSha target
        , plannedCommand = mainCommand (langTest plan)
        , plannedFetch = if langFetch plan == clone then clone else clone <> " && " <> langFetch plan
        , plannedTest = maybe "true" (\t -> restoreConfig <> " && " <> t) (langTest plan)
        , plannedSources = sourcesOf (langFetch plan)
        , plannedLocalnet = localnet
        }
    subjectOf t = targetRepo t <> " at " <> targetSha t

-- | The project's own command, as the comment shows it: the last command
-- of the test's chain.
mainCommand :: Maybe Text -> Text
mainCommand = maybe "no test" (lastSegment . lastAnd)
  where
    lastAnd t = case T.breakOnEnd " && " t of
      (_, rest) | T.null (T.strip rest) -> t
      (_, rest) -> rest
    lastSegment cmd = T.strip (T.takeWhile (/= ';') cmd)

-- | The run of one template the model asked for: the same fetch its
-- repository's plan makes, and the template's command as its test. The
-- model's arguments are checked before any of it is planned.
planQueued :: Versions -> Target -> ProjectFiles -> QueuedRun -> Either Text PlannedRun
planQueued versions target files queued = do
  if not (validRepo (targetRepo target)) || not (validRef (targetSha target))
    then Left ("the repository or its commit is not one the test environment clones: " <> targetRepo target)
    else do
      command <- templateCommand (queuedTemplate queued) (queuedArgs queued)
      let clone = cloneCommand (targetRepo target) (targetSha target)
          fetch = case firstLanguage of
            Just plan -> langFetch plan
            Nothing -> clone
      pure
        plannedRun
          { plannedId = queuedId queued
          , plannedRepo = targetRepo target <> " at " <> targetSha target
          , plannedSha = targetSha target
          , plannedCommand = command
          , plannedFetch = fetch
          , plannedTest = restoreConfig <> " && " <> command
          , plannedSources = sourcesOf fetch
          , plannedLocalnet = if queuedLocalnet queued then pickVersion files versions else Nothing
          }
  where
    firstLanguage
      | hasFile "package.json" files = nodePlan files
      | hasFile "Cargo.toml" files = Just (rustPlan files)
      | hasFile "pyproject.toml" files || hasFile "setup.py" files = Just (pythonPlan files (targetSha target))
      | hasFile "go.mod" files = Just (goPlan files)
      | otherwise = Nothing
    plannedRun =
      PlannedRun
        { plannedId = queuedId queued
        , plannedRepo = targetRepo target
        , plannedSha = targetSha target
        , plannedCommand = ""
        , plannedFetch = ""
        , plannedTest = ""
        , plannedSources = []
        , plannedLocalnet = Nothing
        }

-- | The runs of a review in order: each target's planned runs, then the
-- model's, each within the limits of its kind. A target whose build files
-- could not be read, or whose repository or commit is not one the test
-- environment clones, contributes none.
planAll :: TestLimits -> Versions -> (Target -> Maybe ProjectFiles) -> [Target] -> [QueuedRun] -> [PlannedRun]
planAll limits versions filesAt targets queued =
  take (testPlannedRuns limits) (concatMap (\t -> maybe [] (planRepo t) (filesAt t)) targets)
    <> take (testAgentRuns limits) (mapMaybe queuedPlan queued)
  where
    -- The queued runs each name their own target; a run whose arguments the
    -- template refuses is dropped, and its refusal reaches the result as a
    -- note of the job, not as a planned run.
    queuedPlan q = case find ((== queuedRepo q) . targetRepo) targets of
      Just target -> case filesAt target of
        Just files -> either (const Nothing) Just (planQueued versions target files q)
        Nothing -> Nothing
      Nothing -> Nothing
