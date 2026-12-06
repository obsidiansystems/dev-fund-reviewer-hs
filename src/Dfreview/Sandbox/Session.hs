-- | One session of the test environment. A session serves one review. It
-- opens a disk of a fixed size, an internal network and a proxy, runs every
-- planned run in two containers each, and removes all of it again.
--
-- Every container and network of a session carries the session's labels
-- ("Dfreview.Sandbox.Names"), so that the host's reaper can remove what a
-- crashed session leaves behind.
module Dfreview.Sandbox.Session
  ( SessionConfig (..)
  , runSession
  ) where

import Control.Exception (bracket, finally)
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, getCurrentTime)
import Dfreview.Config (ContainerLimits (..), TestLimits (..))
import Dfreview.Json (sha256Hex)
import Dfreview.Sandbox.Disk (Workspace (..), withWorkspace)
import Dfreview.Sandbox.Docker
import Dfreview.Sandbox.Images (Images (..))
import Dfreview.Sandbox.Localnet (LocalnetConfig (..), withLocalnet)
import Dfreview.Sandbox.Names
import Dfreview.Sandbox.Output
import Dfreview.Sandbox.Proxy (HostGroups, ProxyConfig (..), accessLogLines, approvedHosts, refusedHosts, withProxy)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Sandbox (LogFile (..), Network (..), PlannedRun (..), RunRecord (..))
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)

-- | What a session is given: its identity, its folder, its limits, the
-- images it runs, and the hosts its proxy may reach.
data SessionConfig = SessionConfig
  { sessionId :: Text
  -- ^ A name for the session, made from the review it serves.
  , sessionDir :: FilePath
  -- ^ The session's own folder, under the host's folder of sessions.
  , sessionLimits :: TestLimits
  , sessionDeadline :: UTCTime
  , sessionImages :: Images
  , sessionLogDir :: FilePath
  -- ^ Where each run's log is kept: the @logs@ folder of the run folder,
  -- where the jobs that read a log look for it.
  , sessionHostGroups :: HostGroups
  , sessionRepository :: FilePath
  -- ^ The bot's repository, whose @sandbox\/localnet\/@ holds the pins.
  }
  deriving stock (Eq, Show)

-- | A session that is open: what every run of it needs to know.
data Open = Open
  { openConfig :: SessionConfig
  , openRuntime :: Text
  , openWork :: FilePath
  -- ^ The session's disk, where each run has a folder.
  , openNumber :: Int
  -- ^ Which of the session subnets this session got.
  , openProxyUrl :: Text
  }

-- | The session's short name, which is part of every name it gives.
tagOf :: SessionConfig -> Text
tagOf = sessionTag . sessionId

labelsOf :: SessionConfig -> Labels
labelsOf config = Labels{labelsSession = tagOf config, labelsDeadline = sessionDeadline config}

-- | Run every run of a review in one session.
--
-- Each run fetches its dependencies on the session's network, through the
-- proxy, and then builds and tests with no network, or on the session's one
-- LocalNet when the run asked for it. A run that cannot start gets a record
-- that says why, and the other runs go on. No session opens on a runtime
-- that is not gVisor's.
runSession :: SessionConfig -> [PlannedRun] -> IO [RunRecord]
runSession config runs = do
  runtime <- runtimeName
  case runtimeRefusal runtime of
    Just why -> pure (map (`notRun` why) runs)
    Nothing -> do
      createDirectoryIfMissing True (sessionLogDir config)
      finished <- withWorkspace (sessionDir config) (testDiskGiB (sessionLimits config)) $ \workspace ->
        bracket (openNetwork config) (\_ -> removeNetwork (sessionNetwork (tagOf config))) $ \case
          Nothing -> pure (map (`notRun` "the session's network could not be created") runs)
          Just number ->
            withProxy (proxyOf config runtime number runs) $ \proxyUrl ->
              runWithLocalnet
                Open
                  { openConfig = config
                  , openRuntime = runtime
                  , openWork = workspaceDir workspace
                  , openNumber = number
                  , openProxyUrl = proxyUrl
                  }
                runs
      pure $ case finished of
        Right records -> records
        Left problem -> map (`notRun` ("the session's disk could not be made: " <> problem)) runs

-- | The session's proxy: on the session's network at its fixed address,
-- allowing the package sources that the runs' fetch commands use.
proxyOf :: SessionConfig -> Text -> Int -> [PlannedRun] -> ProxyConfig
proxyOf config runtime number runs =
  ProxyConfig
    { proxyDir = sessionDir config
    , proxyName = proxyContainer (tagOf config)
    , proxyLabels = labelsOf config
    , proxyNetwork = sessionNetwork (tagOf config)
    , proxyAddress = sessionProxyAddress number
    , proxySubnet = sessionSubnet number
    , proxyHosts = approvedHosts (sessionHostGroups config) (concatMap plannedSources runs)
    , proxyImage = imagesProxy (sessionImages config)
    , proxyRuntime = runtime
    }

-- | Run the runs, with the LocalNet that the first of them asked for.
-- When the LocalNet does not start, the runs that asked for one are not
-- run, and the others run as usual.
runWithLocalnet :: Open -> [PlannedRun] -> IO [RunRecord]
runWithLocalnet open runs =
  case listToMaybe [version | run <- runs, Just version <- [plannedLocalnet run]] of
    Nothing -> mapM (oneRun open Nothing) runs
    Just version -> do
      bundles <- localnetRoot
      let localnet = localnetOf open bundles version
          network = internalName (localnetNetwork localnet)
      started <- withLocalnet localnet (mapM (oneRun open (Just network)) runs)
      case started of
        Right records -> pure records
        Left why -> mapM (withoutLocalnet version why) runs
  where
    withoutLocalnet version why run = case plannedLocalnet run of
      Just _ -> pure (notRun run ("its LocalNet " <> version <> " could not be started: " <> why))
      Nothing -> oneRun open Nothing run

-- | The session's LocalNet: on a network of its own, with Postgres's data
-- on the session's disk.
localnetOf :: Open -> FilePath -> Text -> LocalnetConfig
localnetOf open bundles version =
  LocalnetConfig
    { localnetRepository = sessionRepository config
    , localnetBundles = bundles
    , localnetVersion = version
    , localnetNetwork =
        InternalNetwork
          { internalName = localnetProject (tagOf config)
          , internalBridge = localnetBridge (openNumber open)
          , internalSubnet = localnetSubnet (openNumber open)
          , internalRole = "localnet"
          }
    , localnetLabels = labelsOf config
    , localnetDataDir = openWork open </> "localnet-pg"
    , localnetLog = sessionLogDir config </> "localnet.log"
    }
  where
    config = openConfig open

-- | One run: its two phases in two containers, its result classified, and
-- its log kept under the run's id with its digest. A run that the plan
-- skips is not started. A run with no test command stops after phase 1.
oneRun :: Open -> Maybe Text -> PlannedRun -> IO RunRecord
oneRun open localnet run = do
  now <- getCurrentTime
  case plannedSkip run of
    Just why -> pure (notRun run why)
    Nothing | now > sessionDeadline config -> pure (notRun run "time limit: the review's run window ended before the run could start")
    Nothing -> do
      let network = networkPlanOf open localnet run
          hasTest = not (T.null (plannedTest run))
      fetch <- onePhase open network run Fetch
      test <- if phaseExit fetch == Just 0 && hasTest then Just <$> onePhase open network run Test else pure Nothing
      let (status, detail) = classify fetch test
          name = plannedId run <> ".log"
          bytes = combinedLog fetch test
          final = fromMaybe fetch test
      TIO.writeFile (sessionLogDir config </> T.unpack name) bytes
      pure
        RunRecord
          { recordId = plannedId run
          , recordRepo = plannedRepo run
          , recordSha = plannedSha run
          , recordCommand = plannedCommand run
          , recordStatus = status
          , recordDetail = detail
          , recordExit = phaseExit final
          , recordTimedOut = phaseTimedOut final
          , recordNetwork = if T.null (networkTest network) then Offline else Localnet
          , recordTests = testCounts (phaseLog final)
          , recordLog = Just LogFile{logName = name, logBytes = T.length bytes, logSha256 = sha256Hex (TE.encodeUtf8 bytes)}
          }
  where
    config = openConfig open

-- | The networks one run gets: the session's for its fetch, and the
-- LocalNet's for its test when the run asked for one.
networkPlanOf :: Open -> Maybe Text -> PlannedRun -> NetworkPlan
networkPlanOf open localnet run =
  NetworkPlan
    { networkFetch = sessionNetwork (tagOf (openConfig open))
    , networkTest = if isNothing (plannedLocalnet run) then "" else fromMaybe "" localnet
    , networkProxyUrl = openProxyUrl open
    , networkHosts = []
    }

-- | One phase of one run, in its own container, within the time limit of
-- a step. The container is removed afterwards whatever became of it, which
-- also ends one that outlived its time limit.
onePhase :: Open -> NetworkPlan -> PlannedRun -> Phase -> IO PhaseOutcome
onePhase open network run phase = do
  let config = openConfig open
      limits = sessionLimits config
      dir = openWork open </> T.unpack (plannedId run)
      logFile = sessionLogDir config </> T.unpack (plannedId run <> "-" <> phaseName phase <> ".log")
      container =
        Container
          { containerName = runContainer (tagOf config) (plannedId run) (phaseName phase)
          , containerImage = imagesRun (sessionImages config)
          , containerRuntime = openRuntime open
          , containerLabels = labelsOf config
          , containerDir = dir
          , containerPhase = phase
          , containerCommand = phaseCommand (if phase == Fetch then plannedFetch run else plannedTest run) phase
          , containerNetwork = network
          }
  -- the container's unprivileged user must be able to write to the folder
  createDirectoryIfMissing True dir
  setFileMode dir 0o777
  -- Runs go one at a time, so the lines the proxy logs during a fetch are
  -- that fetch's own.
  let proxyLog = if phase == Fetch then accessLogLines (proxyContainer (tagOf config)) (sessionDir config </> "proxy-access.log") else pure []
  before <- length <$> proxyLog
  (code, timedOut) <-
    runDockerCapped
      (containerLogMiB (testContainer limits) * 1024 * 1024)
      []
      (containerArgs (testContainer limits) container)
      (testMinutesPerStep limits * 60)
      logFile
      `finally` runDocker (containerRemoveArgs (containerName container)) 60 "/dev/null"
  refused <- refusedHosts . drop before <$> proxyLog
  logged <- readLog logFile
  pure PhaseOutcome{phaseExit = code, phaseTimedOut = timedOut, phaseLog = logged, phaseRefused = refused}

-- | A phase's log, read back from its file, which 'runDocker' kept to at
-- most 'logCapBytes'. Bytes that are not UTF-8 become U+FFFD, since a cut
-- or a binary can leave them. Empty when the file is not there.
readLog :: FilePath -> IO Text
readLog path = do
  present <- doesFileExist path
  if present then TE.decodeUtf8Lenient <$> BS.readFile path else pure ""

combinedLog :: PhaseOutcome -> Maybe PhaseOutcome -> Text
combinedLog fetch test = phaseLog fetch <> "\n" <> maybe "" phaseLog test

-- | The record of a run that never started, with the reason and no log.
notRun :: PlannedRun -> Text -> RunRecord
notRun run why =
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

-- | Where a session starts looking for a free subnet, from 1 to 200. It is
-- derived from the session's id, so two sessions rarely start at the same
-- number.
firstNumber :: Text -> Int
firstNumber = (+ 1) . (`mod` 200) . T.foldl' step 0
  where
    step acc char = (acc * 31 + fromEnum char) `mod` 200

-- | Create the session's network. Docker refuses a subnet that another
-- network on the host already uses, so up to five subnets are tried. The
-- result is the number of the subnet that worked.
openNetwork :: SessionConfig -> IO (Maybe Int)
openNetwork config = go (take 5 candidates)
  where
    start = firstNumber (sessionId config)
    candidates = [1 + (number - 1) `mod` 200 | number <- [start ..]]
    go = \case
      [] -> pure Nothing
      number : rest -> do
        let network =
              InternalNetwork
                { internalName = sessionNetwork (tagOf config)
                , internalBridge = sessionBridge number
                , internalSubnet = sessionSubnet number
                , internalRole = "session"
                }
        (code, _) <- runDocker (networkCreateArgs (labelsOf config) network) 60 "/dev/null"
        if code == Just 0 then pure (Just number) else go rest

-- | Remove one of the session's networks.
removeNetwork :: Text -> IO ()
removeNetwork name = do
  _ <- runDocker (networkRemoveArgs name) 30 "/dev/null"
  pure ()
