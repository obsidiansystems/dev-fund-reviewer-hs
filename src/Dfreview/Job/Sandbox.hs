-- | The sandbox job: it reads the review's plan, has the test environment
-- run it in one session, and writes @sandbox.json@, signed when the host's
-- key is given. With no test environment, every run is a record that says
-- the run was not started.
module Dfreview.Job.Sandbox
  ( planOf
  , sandboxJob
  , targetRecord
  , filesAt
  ) where

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Artifact (Name (..))
import Dfreview.Checks.Input (reportText)
import Dfreview.Checks.Versions (claimedPackages)
import Dfreview.Config (Root (..))
import Dfreview.Config.Limits (Limits (..))
import Dfreview.GitHub (GhError (..), GitHub, TreeAnswer (..), describeError, getTree, ghRaw, logUnread)
import Dfreview.Job.Env (Env (..), readInput, readOptionalInput, writeResult)
import Dfreview.Sandbox.Docker (hostCommands)
import Dfreview.Sandbox.Images (Pinned (..), findImages, loadImages)
import Dfreview.Sandbox.Localnet (loadVersions)
import Dfreview.Sandbox.Names (sandboxRoot, sessionDirName, sessionTag)
import Dfreview.Sandbox.Plan (cloneable, planAll, rerunPlaces, unbuilt)
import Dfreview.Sandbox.Plan.DamlPackages (neededPackages, packageFiles, withoutPin)
import Dfreview.Sandbox.Project (ProjectFiles (..), emptyFiles, filesFound, folderFiles, hasFile, wantedFiles)
import Dfreview.Sandbox.Proxy (loadHostGroups)
import Dfreview.Sandbox.Session (SessionConfig (..), runSession)
import Dfreview.Sandbox.Signing (planDigest, signResult)
import Dfreview.Steps (andThen)
import Dfreview.Types.Artifacts (StaticAnalysisArtifact (..))
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Milestone (Context (..), Target (..))
import Dfreview.Types.Run (RunInfo (..))
import Dfreview.Types.Sandbox (Network (..), Plan (..), PlannedRun (..), QueuedRun (..), RunRecord (..), SandboxResult (..), Signed, ownIdOf, subjectOf)
import Dfreview.Types.Writes (StartArtifact (..))
import System.Directory (makeAbsolute)
import System.FilePath ((</>))

-- | What a review asks the test host to run: the plan's own fields, the
-- digest of which names it to every other job.
planOf :: StartArtifact -> StaticAnalysisArtifact -> [QueuedRun] -> Plan
planOf start checks queued =
  Plan
    { planIssue = startIssue start
    , planRun = runId (startRun start)
    , planAttempt = runAttempt (startRun start)
    , planDeadline = startDeadline start
    , planTargets = contextTargets context
    , planPackages = claimedPackages (reportText context)
    , planQueued = queued
    }
  where
    context = checksContext checks

-- | The files of one target's build, read at its commit from GitHub: those
-- of its root ('withoutPin') and those in its folders that GitHub's list of its
-- paths shows ('Dfreview.Sandbox.Project.folderFiles'), then the ones its Daml
-- packages keep in their own folders. No file is asked for that the list
-- does not show. When GitHub gives no whole list, only the root's
-- 'wantedFiles' and those of the packages its @multi-package.yaml@ lists are
-- read. A file GitHub does not have is simply absent; any other failed read is
-- an error the target's record names. Last come, step by step, the packages
-- whose DARs the others take ('neededPackages').
filesAt :: GitHub -> Target -> IO (Either Text ProjectFiles)
filesAt gh target = do
  answer <- getTree gh (targetRepo target) (targetSha target)
  tree <- case answer of
    Right (TreeAnswer paths) -> pure (Just (Set.fromList paths))
    Left problem ->
      Nothing <$ logUnread ("the list of the files of " <> targetRepo target) "the review runs no project in its folders" problem
  let listed = filter (\path -> maybe True (Set.member path) tree)
  (fmap withoutPin <$> withFiles (listed wantedFiles) emptyFiles{projectPaths = tree}) `andThen` \root ->
    withFiles (maybe [] folderFiles (projectPaths root)) root `andThen` \files ->
      withFiles (listed (packageFiles files)) files `andThen` withNeeded
  where
    withNeeded files = case neededPackages files of
      [] -> pure (Right files)
      needed ->
        -- the file of a package past 'packageCap' was read before
        withFiles (filter (not . (`hasFile` files)) (map (</> "daml.yaml") needed)) files `andThen` \found ->
          withNeeded found{projectNeeded = projectNeeded files <> needed}
    -- the files read so far with those that GitHub has at these paths
    withFiles paths files = fmap (adding files . filesFound . zip paths) . sequence <$> mapM readOne paths
    adding files found = files{projectMap = projectMap files <> projectMap found}
    readOne path = do
      answer <- ghRaw gh (targetRepo target) (targetSha target) path
      pure $ case answer of
        Right text -> Right (Just text)
        Left GhNotFound -> Right Nothing
        Left problem -> Left (describeError problem)

-- | Run the plan of a run folder in the test environment and write
-- @sandbox.json@, signed when given the host's secret key.
sandboxJob :: Env -> Maybe Ed.SecretKey -> IO Signed
sandboxJob env secretKey = do
  start <- readInput env Start
  checks <- readInput env Checks
  queued <- readOptionalInput env Queued
  let plan = planOf start checks (fromMaybe [] queued)
      targets = planTargets plan
      limits = limitsTestEnvironment (envLimits env)
      rootDir = case envRoot env of Root dir -> dir
  readFiles <- mapM (\target -> if cloneable target then filesAt (envGitHub env) target else pure (Right emptyFiles)) targets
  versions <- loadVersions rootDir
  images <- loadImages (envRoot env)
  groups <- loadHostGroups rootDir
  let found = Map.fromList [((targetRepo target, targetSha target), files) | (target, files) <- zip targets readFiles]
      filesOf' target = case Map.lookup (targetRepo target, targetSha target) found of
        Just (Right files) -> Just files
        _ -> Nothing
      imageSdks = either (const []) pinnedDamlSdks images
      planned = planAll limits versions imageSdks filesOf' plan
      -- why the review runs nothing of a target, or what it leaves out of it
      untested target = either (Just . ("its build files could not be read: " <>)) (unbuilt limits imageSdks planned target)
      untestedTargets = [targetRecord target why | (target, files) <- zip targets readFiles, Just why <- [untested target files]]
  -- The test host keeps every session under one folder, where its reaper
  -- looks for what a crashed session left. A developer's unsigned run keeps
  -- its session in the run folder. Docker reads a relative path as the
  -- name of a volume, so this path is made absolute.
  sessionRoot <- case secretKey of
    Just _ -> sandboxRoot
    Nothing -> makeAbsolute (envDir env </> "sandbox")
  let session = T.intercalate "-" (map (T.pack . show) [planIssue plan, planRun plan, planAttempt plan])
  ids <- either (pure . Left) findImages images
  records <- case ids of
    Right loaded -> do
      let config =
            SessionConfig
              { sessionId = session
              , sessionDir = sessionRoot </> sessionDirName (sessionTag session)
              , sessionLogDir = envDir env </> "logs"
              , sessionLimits = limits
              , sessionDeadline = planDeadline plan
              , sessionImages = loaded
              , sessionHostGroups = groups
              , sessionRepository = rootDir
              , sessionReruns = rerunPlaces limits planned
              }
      sessionRecords <- runSession hostCommands config planned
      pure (sessionRecords <> untestedTargets)
    Left problem ->
      pure (map (notStart ("the test environment's images are not there: " <> problem)) planned <> untestedTargets)
  let result =
        SandboxResult
          { resultPlanSha256 = planDigest plan
          , resultIssue = planIssue plan
          , resultRun = planRun plan
          , resultRuns = records
          , resultNotes = notesOf records
          }
  let signed = signResult secretKey result
  _ <- writeResult env Sandbox signed
  pure signed

-- | A planned run that was never started, with the reason.
notStart :: Text -> PlannedRun -> RunRecord
notStart why run =
  RunRecord
    { recordId = plannedId run
    , recordRepo = plannedRepo run
    , recordSha = plannedSha run
    , recordCommand = plannedCommand run
    , recordStatus = Unverified
    , recordDetail = "not run: " <> why
    , recordExit = Nothing
    , recordTimedOut = False
    , recordNetwork = Offline
    , recordTests = Nothing
    , recordLog = Nothing
    }

-- | One target that the review runs nothing of, or not all of, and why: its
-- build files could not be read, or what 'unbuilt' says. Its id is of a kind
-- of its own, since the first run of the target's root has the same subject.
targetRecord :: Target -> Text -> RunRecord
targetRecord target why =
  RunRecord
    { recordId = ownIdOf "unbuilt" subject
    , recordRepo = subject
    , recordSha = targetSha target
    , recordCommand = ""
    , recordStatus = Unverified
    , recordDetail = "not run: " <> why
    , recordExit = Nothing
    , recordTimedOut = False
    , recordNetwork = Offline
    , recordTests = Nothing
    , recordLog = Nothing
    }
  where
    subject = subjectOf target

-- | The notes a result carries: what the review's reader must know about
-- the runs it names.
notesOf :: [RunRecord] -> [Text]
notesOf records = mapMaybe noteOf records
  where
    noteOf record = case recordStatus record of
      Unverified -> Just (recordDetail record)
      _ -> Nothing
