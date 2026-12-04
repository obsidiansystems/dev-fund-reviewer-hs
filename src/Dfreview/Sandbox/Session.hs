-- | One session of the test environment: its workspace folder, its internal
-- network and its proxy, opened before the first run and taken down after
-- the last, with every run's two containers in between. Every address and
-- network name is made for the session, so two sessions on one host never
-- share one.
module Dfreview.Sandbox.Session
  ( SessionConfig (..)
  , runSession
  , subnetOf
  ) where

import Control.Exception (bracket, finally)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, getCurrentTime)
import Dfreview.Config (TestLimits (..))
import Dfreview.Json (sha1Hex, sha256Hex)
import Dfreview.Sandbox.Docker
import Dfreview.Sandbox.Localnet (LocalnetConfig (..), withLocalnet)
import Dfreview.Sandbox.Output
import Dfreview.Sandbox.Proxy (HostGroups, ProxyConfig (..), approvedHosts, withProxy)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Sandbox (LogFile (..), Network (..), PlannedRun (..), RunRecord (..))
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))

-- | What a session needs: its identity, the folder it keeps its files in,
-- its limits, the images it runs, and the approved hosts of its proxy.
data SessionConfig = SessionConfig
  { sessionId :: Text
  -- ^ A name for the session, from the review it serves.
  , sessionDir :: FilePath
  -- ^ The session's own folder, under the run folder's @sandbox/@.
  , sessionLimits :: TestLimits
  , sessionDeadline :: UTCTime
  , sessionImages :: Images
  , sessionLogDir :: FilePath
  -- ^ Where each run's log is kept: the @logs@ folder of the run folder,
  -- where the jobs that read a log look for it.
  , sessionHostGroups :: HostGroups
  , sessionLocalnetRoot :: FilePath
  -- ^ The repository whose @sandbox/localnet/@ holds the compose trees.
  }
  deriving stock (Eq, Show)

-- | The subnet of the session's network, which the @n@th session gets.
-- Docker may find it in use by another host network; the session then asks
-- for the next one.
subnetOf :: Int -> Text
subnetOf n = "10.231." <> T.pack (show n) <> ".0/24"

-- | The proxy's own address on that network.
proxyAddressOf :: Int -> Text
proxyAddressOf n = "10.231." <> T.pack (show n) <> ".2"

-- | The LocalNet's network address, apart from the session's other network.
localnetSubnetOf :: Int -> Text
localnetSubnetOf n = "10.232." <> T.pack (show n) <> ".0/24"

-- | Where a session id starts looking for a subnet, in 1 to 200, so two
-- sessions of different reviews rarely meet and a retry finds a free one.
sessionNumber :: Text -> Int
sessionNumber = (+ 1) . (`mod` 200) . T.foldl' step 0
  where
    step acc char = (acc * 31 + fromEnum char) `mod` 200

-- | A name docker accepts, made from the session id.
sessionSuffix :: Text -> Text
sessionSuffix = T.take 12 . sha1Hex . TE.encodeUtf8

sessionNetworkName, localnetNetworkName, proxyContainerName :: Text -> Text
sessionNetworkName session = "dfr-sbx-" <> sessionSuffix session
localnetNetworkName session = "dfr-ln-" <> sessionSuffix session
proxyContainerName session = "dfr-sbx-proxy-" <> sessionSuffix session

-- | Run every run of a review in one session: each planned run's fetch on
-- the proxy network, then its test with no route out, or on the session's
-- one LocalNet when the run asked for it. A run that cannot start is a
-- record that says so, and loses none of the others.
runSession :: SessionConfig -> [PlannedRun] -> IO [RunRecord]
runSession config runs = do
  let dir = sessionDir config
  createDirectoryIfMissing True (sessionLogDir config)
  runtime <- runtimeName
  let name = sessionNetworkName (sessionId config)
      start = sessionNumber (sessionId config)
  bracket (openNetwork name subnetOf start) (\_ -> removeNetwork name) $ \opened ->
    case opened of
      Nothing -> pure (map noNetwork runs)
      Just number -> do
        let proxy =
              ProxyConfig
                { proxyDir = dir
                , proxyName = proxyContainerName (sessionId config)
                , proxyNetwork = name
                , proxyAddress = proxyAddressOf number
                , proxySubnet = subnetOf number
                , proxyHosts = approvedHosts (sessionHostGroups config) (concatMap plannedSources runs)
                , proxyImage = imagesProxy (sessionImages config)
                }
        withProxy proxy $ \proxyUrl ->
          runWithLocalnet config runtime number proxyUrl runs

-- | The runs of one session, with the one LocalNet the runs asked for
-- started on first need. A LocalNet that would not start leaves the runs
-- that asked for it unverified and runs the others as if none had.
runWithLocalnet :: SessionConfig -> Text -> Int -> Text -> [PlannedRun] -> IO [RunRecord]
runWithLocalnet config runtime number proxyUrl runs =
  case listToMaybe [version | run <- runs, Just version <- [plannedLocalnet run]] of
    Nothing -> runAll Nothing
    Just version -> do
      let network = localnetNetworkName (sessionId config)
          localnet =
            LocalnetConfig
              { localnetRoot = sessionLocalnetRoot config
              , localnetVersion = version
              , localnetNetwork = network
              , localnetSubnet = localnetSubnetOf number
              , localnetProject = network
              , localnetSession = sessionId config
              , localnetDeadline = sessionDeadline config
              , localnetDataDir = sessionDir config </> "localnet-pg"
              , localnetLog = sessionDir config </> "localnet.log"
              }
      started <- withLocalnet localnet (runAll (Just network))
      case started of
        Just records -> pure records
        Nothing -> mapM fallback runs
  where
    runAll localnetNetwork' =
      mapM (oneRun config runtime proxyUrl localnetNetwork') runs
    fallback run = case plannedLocalnet run of
      Just wanted -> pure (localnetFailed run wanted)
      Nothing -> oneRun config runtime proxyUrl Nothing run

-- | One run: its two phases in two containers, its result classified, and
-- its log kept by name with its digest.
oneRun :: SessionConfig -> Text -> Text -> Maybe Text -> PlannedRun -> IO RunRecord
oneRun config runtime proxyUrl localnetNetwork' run = do
  now <- getCurrentTime
  if now > sessionDeadline config
    then pure (notRun run "time limit: the review's run window ended before the run could start")
    else do
      let network = networkPlanOf config proxyUrl localnetNetwork' run
      fetch <- onePhase config runtime network run Fetch
      test <- if phaseExit fetch == Just 0 then Just <$> onePhase config runtime network run Test else pure Nothing
      let (status, detail) = classify fetch test
          logName = plannedId run <> ".log"
          bytes = combinedLog fetch test
      TIO.writeFile (sessionLogDir config </> T.unpack logName) bytes
      pure
        RunRecord
          { recordId = plannedId run
          , recordRepo = plannedRepo run
          , recordSha = plannedSha run
          , recordCommand = plannedCommand run
          , recordStatus = status
          , recordDetail = detail
          , recordExit = phaseExit (fromMaybe fetch test)
          , recordTimedOut = phaseTimedOut (fromMaybe fetch test)
          , recordNetwork = if T.null (networkTest network) then Offline else Localnet
          , recordTests = testCounts (phaseLog (fromMaybe fetch test))
          , recordLog = Just LogFile {logName = logName, logBytes = T.length bytes, logSha256 = sha256Hex (TE.encodeUtf8 bytes)}
          }

-- | The networks one run gets: the session's for its fetch, and its
-- LocalNet's for its test when it asked for one.
networkPlanOf :: SessionConfig -> Text -> Maybe Text -> PlannedRun -> NetworkPlan
networkPlanOf config proxyUrl localnetNetwork' run =
  NetworkPlan
    { networkFetch = sessionNetworkName (sessionId config)
    , networkTest = if plannedLocalnet run == Nothing then "" else fromMaybe "" localnetNetwork'
    , networkProxyUrl = proxyUrl
    , networkHosts = []
    }

-- | One phase of one run, in its own container, within the step's time
-- limit. A phase that docker could not run is one that did nothing.
onePhase :: SessionConfig -> Text -> NetworkPlan -> PlannedRun -> Phase -> IO PhaseOutcome
onePhase config runtime network run phase = do
  let limits = testContainer (sessionLimits config)
      minutes = testMinutesPerStep (sessionLimits config)
      name = "dfr-sbx-" <> plannedId run <> "-" <> (if phase == Fetch then "fetch" else "test")
      dir = sessionDir config </> T.unpack (plannedId run)
      logFile = sessionLogDir config </> T.unpack (plannedId run <> (if phase == Fetch then "-fetch" else "-test") <> ".log")
      command = phaseCommand (if phase == Fetch then plannedFetch run else plannedTest run) phase
      args = containerArgs limits runtime (imagesRun (sessionImages config)) name dir phase command network
  createDirectoryIfMissing True dir
  -- the container is removed whatever became of it: one that outlived its
  -- time limit is ended here
  (code, timedOut) <-
    runDocker args (minutes * 60) logFile
      `finally` runDocker (containerRemoveArgs name) 60 "/dev/null"
  logged <- T.take logLimit <$> readLog logFile
  pure PhaseOutcome {phaseExit = code, phaseTimedOut = timedOut, phaseLog = logged, phaseRefused = []}

-- | The characters kept of one phase's log.
logLimit :: Int
logLimit = 10_000_000

-- | A phase's log, read back from its file, empty when the file is not
-- there.
readLog :: FilePath -> IO Text
readLog path = do
  present <- doesFileExist path
  if present then TIO.readFile path else pure ""

combinedLog :: PhaseOutcome -> Maybe PhaseOutcome -> Text
combinedLog fetch test = phaseLog fetch <> "\n" <> maybe "" phaseLog test

-- | A run that never started: what its record says, and no log.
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

-- | A run whose LocalNet could not be started.
localnetFailed :: PlannedRun -> Text -> RunRecord
localnetFailed run version =
  notRun run ("its LocalNet " <> version <> " could not be started")

-- | A run of a session whose network could not be created.
noNetwork :: PlannedRun -> RunRecord
noNetwork run = notRun run "the session's network could not be created"

-- | Create the session's network on the first subnet of a few that docker
-- does not find taken. 'Nothing' when none of them is free.
openNetwork :: Text -> (Int -> Text) -> Int -> IO (Maybe Int)
openNetwork name subnetAt start = go (4 :: Int) [start .. start + 4]
  where
    go :: Int -> [Int] -> IO (Maybe Int)
    go 0 _ = pure Nothing
    go _ [] = pure Nothing
    go tries (number : rest) = do
      (code, _) <- runDocker (networkCreateArgs name (subnetAt (wrap number))) 60 "/dev/null"
      if code == Just 0 then pure (Just (wrap number)) else go (tries - 1) rest
    wrap number = 1 + (number - 1) `mod` 200

-- | Remove one of the session's networks.
removeNetwork :: Text -> IO ()
removeNetwork name = do
  _ <- runDocker (networkRemoveArgs name) 30 "/dev/null"
  pure ()
