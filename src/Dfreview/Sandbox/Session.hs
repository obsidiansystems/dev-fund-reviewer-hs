-- | One session of the test environment. A session serves one review, or a
-- person who looks at a LocalNet ("Dfreview.Host.Admin.LocalnetOpen"). It
-- opens a disk of a fixed size, an internal network and a proxy, runs every
-- planned run in containers of its own ("Dfreview.Sandbox.Session.Run"),
-- and removes all of it again. When a run needs a node, the session also
-- starts one LocalNet and a second network for the runs that use it.
--
-- Every container and network of a session carries the session's labels
-- ("Dfreview.Sandbox.Names"), so that the host's reaper can remove what a
-- crashed session leaves behind.
module Dfreview.Sandbox.Session
  ( SessionConfig (..)
  , runSession
  , sessionEnd
  ) where

import Control.Exception (bracket)
import Control.Monad (forM_, join, when)
import Data.Maybe (catMaybes, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, getCurrentTime)
import Dfreview.Config.Limits (TestLimits (..), minutesAfter, testsEndBy)
import Dfreview.Sandbox.Disk (Workspace (..), withWorkspace)
import Dfreview.Sandbox.Docker
import Dfreview.Sandbox.Images (Images (..))
import Dfreview.Sandbox.Localnet (LocalnetConfig (..), bringUpSeconds, withLocalnet)
import Dfreview.Sandbox.Localnet.Attach (AttachConfig (..), attachLocalnet)
import Dfreview.Sandbox.Localnet.Health (afterRun)
import Dfreview.Sandbox.Localnet.Tree (pinsDir)
import Dfreview.Sandbox.Names
import Dfreview.Sandbox.Proxy (ProxyConfig (..), approvedHosts, withProxy)
import Dfreview.Sandbox.Session.Run
import Dfreview.Sandbox.Session.Usage (sliceCpu)
import Dfreview.Types.Sandbox (PlannedRun (..), RunRecord (..))
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- | Run every run of a review in one session.
--
-- Each run fetches its dependencies on the session's network, through the
-- proxy, and then builds and tests with no network, or on the session's one
-- LocalNet when the run asked for it. A run that cannot start, or whose log
-- cannot be written, gets a record that says why, and the other runs go on.
-- No session opens on a runtime that is not gVisor's, and none runs anything
-- when its proxy did not start with the check of TLS names. The session ends
-- at 'sessionEnd': no step starts after that, and a step still running then
-- reaches its time limit. No step starts either once the session has used up
-- 'testCpuMinutes' or 'testDownloadGiB'.
runSession :: Commands -> SessionConfig -> [PlannedRun] -> IO [RunRecord]
runSession commands config runs = do
  runtime <- runtimeName
  case runtimeRefusal runtime of
    Just why -> pure (noneRun why)
    Nothing -> do
      opened <- getCurrentTime
      createDirectoryIfMissing True (sessionLogDir config)
      finished <- withWorkspace (sessionDir config) (testDiskGiB (sessionLimits config)) $ \workspace ->
        bracket (openNetwork commands config) (\_ -> removeNetwork commands (sessionNetwork (tagOf config))) $ \case
          Nothing -> pure (noneRun "the session's network could not be created")
          Just number -> do
            let proxy = proxyOf config runtime number (workspaceDir workspace) runs
            proxied <- withProxy commands proxy $ \proxyUrl -> do
              -- read once the proxy runs: its container is in the slice, so the slice is there
              cpuBefore <- sliceCpu commands
              when (isNothing cpuBefore) $
                hPutStrLn stderr "dfreview: the CPU time of the slice cannot be read, so this session's CPU time has no limit"
              runWithLocalnet
                Open
                  { openConfig = config
                  , openCommands = commands
                  , openRuntime = runtime
                  , openWork = workspaceDir workspace
                  , openNumber = number
                  , openProxyUrl = proxyUrl
                  , openProxyLog = proxyLogDir proxy
                  , openEnd = sessionEnd config opened
                  , openCpuBefore = cpuBefore
                  }
                runs
            pure (either noneRun id proxied)
      pure $ case finished of
        Right records -> records
        Left problem -> noneRun ("the session's disk could not be made: " <> problem)
  where
    -- the records of a session that runs nothing, with the reason in each
    noneRun why = map (`notRun` why) runs

-- | When a session that opened at the given time ends: when the test
-- environment's minutes for a review are over, or as long before the
-- review's deadline as the verdicts need ('testsEndBy') when that comes
-- first.
sessionEnd :: SessionConfig -> UTCTime -> UTCTime
sessionEnd config opened = min (testsEndBy limits (sessionDeadline config)) (minutesAfter (testMinutesPerReview limits) opened)
  where
    limits = sessionLimits config

-- | The session's proxy: on the session's network at its fixed address,
-- allowing the package sources that the runs' fetch commands use, with its
-- logs on the session's disk.
proxyOf :: SessionConfig -> Text -> Int -> FilePath -> [PlannedRun] -> ProxyConfig
proxyOf config runtime number work runs =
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
    , proxyLogDir = work </> "proxy-log"
    }

-- | Run the runs, with the LocalNet that the first of them asked for, and
-- after them the reruns on LocalNet of those whose tests needed what one
-- can give ('rerunOf'), as many as 'sessionReruns' says. When no run asked
-- for a LocalNet, it starts for the first rerun, if the session's end and
-- limits still leave room for a run.
--
-- A run that asked for a LocalNet joins the session's run network, where
-- only three of LocalNet's services are ("Dfreview.Sandbox.Localnet.Attach").
-- When the LocalNet does not start, its folders or files cannot be written,
-- or the checks of its run network fail, the runs that asked for one are not
-- run, and the others run as usual. A run that asked for another version is
-- not run.
--
-- The run network is created before the LocalNet and removed after it,
-- since a network cannot be removed while LocalNet's containers are on it.
runWithLocalnet :: Open -> [PlannedRun] -> IO [RunRecord]
runWithLocalnet open runs =
  case listToMaybe [version | run <- runs, Just version <- [plannedLocalnet run]] of
    Nothing -> mapM (oneRun open Nothing) runs >>= withReruns config runs onNewLocalnet
    Just version -> do
      bundles <- localnetRoot
      let localnet = localnetOf open bundles version
          runNetwork = runNetworkOf open
          onLocalnet attached = each version (\run -> oneRun open (Just attached) run >>= afterRun commands localnet)
      started <- inTime (openEnd open) bringUpSeconds (windowEnded <> " before it could start") $ \seconds ->
        bracket (createNetwork commands config runNetwork) (\_ -> removeNetwork commands (internalName runNetwork)) $ \made ->
          if made
            then
              join
                <$> withLocalnet commands seconds localnet (attachLocalnet commands (openEnd open) (attachOf open localnet runNetwork) >>= traverse onLocalnet)
            else pure (Left "its run network could not be created")
      case started of
        Right records -> pure records
        Left why -> each version (withoutLocalnet version why)
  where
    config = openConfig open
    commands = openCommands open
    withoutLocalnet version why run = case plannedLocalnet run of
      Just _ -> pure (notRun run ("its LocalNet " <> version <> " could not be used: " <> why))
      Nothing -> oneRun open Nothing run
    -- each run, and then each rerun, unless it wants another version
    each version act = inTurn runs >>= withReruns config runs inTurn
      where
        inTurn = mapM one
        one run = case plannedLocalnet run of
          Just wanted
            | wanted /= version ->
                pure (notRun run ("this review's LocalNet is Splice " <> version <> "; this run wants Splice " <> wanted))
          _ -> act run
    -- the reruns, on a LocalNet that starts for them when a run may still start
    onNewLocalnet = \case
      [] -> pure []
      reruns ->
        phaseSeconds open Fetch >>= \case
          Left why -> pure (map (`notRun` why) reruns)
          Right _ -> runWithLocalnet open reruns

-- | The records of these runs, and after them those of the reruns that they
-- ask for ('rerunOf'), as many as 'sessionReruns' says. The host's log
-- names each rerun, and each that no place is left for.
withReruns :: SessionConfig -> [PlannedRun] -> ([PlannedRun] -> IO [RunRecord]) -> [RunRecord] -> IO [RunRecord]
withReruns config runs again records = do
  let (due, left) = splitAt (sessionReruns config) (catMaybes (zipWith rerunOf runs records))
      say note = hPutStrLn stderr (T.unpack ("dfreview: " <> note))
  forM_ due $ \(run, why) -> say (plannedId run <> " is " <> why)
  forM_ left $ \(run, why) -> say ("no place is left for " <> plannedId run <> ", " <> why)
  added <- again (map fst due)
  pure (records <> zipWith (\(_, why) record -> record{recordDetail = recordDetail record <> "; " <> why}) due added)

-- | The session's LocalNet run network. Docker gives a run an address
-- from the upper half of its subnet; the lower half holds the fixed
-- addresses of LocalNet's services.
runNetworkOf :: Open -> InternalNetwork
runNetworkOf open =
  InternalNetwork
    { internalName = localnetRunNetwork (tagOf (openConfig open))
    , internalBridge = localnetRunBridge (openNumber open)
    , internalSubnet = localnetRunSubnet (openNumber open)
    , internalIpRange = Just (localnetRunRange (openNumber open))
    , internalRole = "localnet-run"
    }

-- | What attaching the session's LocalNet to its run network needs.
attachOf :: Open -> LocalnetConfig -> InternalNetwork -> AttachConfig
attachOf open localnet runNetwork =
  AttachConfig
    { attachProject = internalName (localnetNetwork localnet)
    , attachRunNetwork = runNetwork
    , attachVersion = localnetVersion localnet
    , attachContainerPrefix = sessionNetwork (tagOf config)
    , attachLabels = labelsOf config
    , attachRuntime = openRuntime open
    , attachImage = imagesRun (sessionImages config)
    , attachScripts = pinsDir (sessionRepository config)
    , attachWork = openWork open </> "localnet"
    , attachLogDir = sessionLogDir config
    }
  where
    config = openConfig open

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
          , internalIpRange = Nothing
          , internalRole = "localnet"
          }
    , localnetLabels = labelsOf config
    , localnetDataDir = openWork open </> "localnet-pg"
    , localnetLog = sessionLogDir config </> "localnet.log"
    }
  where
    config = openConfig open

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
openNetwork :: Commands -> SessionConfig -> IO (Maybe Int)
openNetwork commands config = go (take 5 candidates)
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
                , internalIpRange = Nothing
                , internalRole = "session"
                }
        made <- createNetwork commands config network
        if made then pure (Just number) else go rest

-- | Create one of the session's networks, and say whether that worked.
createNetwork :: Commands -> SessionConfig -> InternalNetwork -> IO Bool
createNetwork commands config network = do
  (code, _) <- runDocker commands (networkCreateArgs (labelsOf config) network) 60 "/dev/null"
  pure (code == Just 0)

-- | Remove one of the session's networks.
removeNetwork :: Commands -> Text -> IO ()
removeNetwork commands name = do
  _ <- runDocker commands (networkRemoveArgs name) 30 "/dev/null"
  pure ()
