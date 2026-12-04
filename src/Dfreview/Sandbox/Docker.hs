-- | The docker command line of one run, and the networks a session makes.
-- Both phases run unprivileged under the gVisor runtime; only phase 1
-- reaches the session's proxy, and phase 2 has no route out at all unless
-- it runs on the review's LocalNet.
module Dfreview.Sandbox.Docker
  ( Phase (..)
  , NetworkPlan (..)
  , Images (..)
  , loadImages
  , containerArgs
  , phaseCommand
  , networkCreateArgs
  , networkRemoveArgs
  , containerRemoveArgs
  , runtimeName
  , runDocker
  , runDockerWithEnv
  ) where

import Control.Exception (IOException, SomeException, try)
import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Char (isHexDigit)
import System.Exit (ExitCode (..))
import Data.Text (Text)
import Data.Text qualified as T
import System.Environment (getEnvironment, lookupEnv)
import System.IO (IOMode (..), withFile)
import System.Process (CreateProcess (..), StdStream (..), proc, terminateProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import Dfreview.Config (ContainerLimits (..), Root (..), rootFile)
import Dfreview.Json (readJsonFile)

-- | The images of the test environment, by id, from @sandbox/images.json@.
data Images = Images
  { imagesRun :: Text
  -- ^ The image that builds and tests the delivered code.
  , imagesProxy :: Text
  -- ^ The image that serves the approved package sources.
  }
  deriving stock (Eq, Show)

-- | The ids of @sandbox/images.json@, when both look like a docker image
-- id and the file can be read.
loadImages :: Root -> IO (Either Text Images)
loadImages root = do
  loaded <- try (readJsonFile path) :: IO (Either IOException (Either Text ImageFile))
  pure $ case loaded of
    Left problem -> Left (T.pack path <> ": " <> T.pack (show problem))
    Right (Left problem) -> Left problem
    Right (Right file)
      | not (imageId (imageFileRun file)) ->
          Left ("sandbox/images.json: the run image id is not sha256:<64 hex>: " <> imageFileRun file)
      | not (imageId (imageFileProxy file)) ->
          Left ("sandbox/images.json: the proxy image id is not sha256:<64 hex>: " <> imageFileProxy file)
      | otherwise -> Right (Images (imageFileRun file) (imageFileProxy file))
  where
    path = rootFile root "sandbox/images.json"

-- | The ids @sandbox/images.json@ names, before they are checked.
data ImageFile = ImageFile
  { imageFileRun :: Text
  , imageFileProxy :: Text
  }

instance FromJSON ImageFile where
  parseJSON = withObject "test environment images" $ \o -> do
    run <- o .: "run" >>= imageIdOf
    proxy <- o .: "proxy" >>= imageIdOf
    pure (ImageFile run proxy)
    where
      imageIdOf = withObject "image" (.: "id")

-- | Whether the text is @sha256:@ and 64 hexadecimal characters.
imageId :: Text -> Bool
imageId text = case T.stripPrefix "sha256:" text of
  Just digest -> T.length digest == 64 && T.all isHexDigit digest
  Nothing -> False

-- | The two containers of one run.
data Phase = Fetch | Test
  deriving stock (Eq, Show)

-- | The networks one run uses: phase 1 fetches on the session's network,
-- through the proxy at @proxyUrl@; phase 2 has no route out (@test@ is
-- empty) unless it runs on the LocalNet network, whose services the run's
-- hosts file names.
data NetworkPlan = NetworkPlan
  { networkFetch :: Text
  -- ^ The session's internal network, where the proxy is.
  , networkTest :: Text
  -- ^ The LocalNet network; empty when phase 2 runs with no network.
  , networkProxyUrl :: Text
  -- ^ The proxy's address on the session's network.
  , networkHosts :: [(Text, Text)]
  -- ^ @name@ and @ip@ of each @--add-host@.
  }
  deriving stock (Eq, Show)

-- | The name of the runtime, from @DFREVIEW_RUNTIME@, @runsc@ by default.
runtimeName :: IO Text
runtimeName = maybe "runsc" T.pack <$> lookupEnv "DFREVIEW_RUNTIME"

-- | The last step of phase 2: the space /tmp has left, which a run that
-- filled it shows.
tmpFree :: Text
tmpFree = "printf '\\n[dfreview] /tmp has %s free\\n' \"$(/bin/stat -f -c '%a of %b blocks' /tmp 2>/dev/null)\""

-- | What a phase's container runs: the planned command, and in phase 2 the
-- restore of the held configuration before it.
phaseCommand :: Text -> Phase -> Text
phaseCommand command phase = case phase of
  Fetch -> command
  Test -> "if [ -d /w/held ]; then cp -a /w/held/. /w/src/; fi && " <> command <> "; dfr_exit=$?; " <> tmpFree <> "; exit $dfr_exit"

-- | The variables a phase gets. Phase 1 reaches the network only through
-- the session's proxy; a tool that ignores the variables fails, it does not
-- bypass. Phase 2 is told every tool it has that it is offline.
envOf :: Text -> Phase -> [(Text, Text)]
envOf proxyUrl phase = commonEnv <> proxyVars
  where
    commonEnv = [("HOME", "/w/home"), ("CI", "1"), ("GIT_TERMINAL_PROMPT", "0")]
    proxyVars = case phase of
      Fetch ->
        [ ("HTTPS_PROXY", proxyUrl)
        , ("https_proxy", proxyUrl)
        , ("HTTP_PROXY", proxyUrl)
        , ("http_proxy", proxyUrl)
        , ("NO_PROXY", "localhost,127.0.0.1,::1")
        , ("no_proxy", "localhost,127.0.0.1,::1")
        ]
      Test -> [("COREPACK_ENABLE_NETWORK", "0"), ("CARGO_NET_OFFLINE", "true"), ("npm_config_offline", "true")]

-- | The arguments of @docker run@ for one phase of a run. There is no
-- @--rm@: the container is inspected for its exit and its OOM kill, then
-- removed; and there is no Docker log, since the run's own log file is the
-- capped one.
containerArgs ::
  ContainerLimits ->
  -- | The runtime's name.
  Text ->
  -- | The image, by its id.
  Text ->
  -- | The container's name.
  Text ->
  -- | The step folder mounted at /w.
  FilePath ->
  Phase ->
  -- | The command the phase runs.
  Text ->
  -- | The run's networks.
  NetworkPlan ->
  [String]
containerArgs limits runtime image name dir phase command network =
  [ "run"
  , "--name"
  , T.unpack name
  , "--runtime"
  , T.unpack runtime
  , "--log-driver"
  , "none"
  , "--network"
  , networkArg
  ]
    <> concat [["--add-host", T.unpack (host <> ":" <> ip)] | (host, ip) <- hosts]
    <> [ "--cap-drop"
       , "ALL"
       , "--security-opt"
       , "no-new-privileges"
       , "--user"
       , "1000:1000"
       , "--read-only"
       , "--tmpfs"
       , "/tmp:rw,exec,nosuid,nodev,size=" <> show (containerTmpGiB limits) <> "g,mode=1777"
       , "--memory"
       , show (containerMemoryGiB limits) <> "g"
       , "--memory-swap"
       , show (containerMemoryGiB limits) <> "g"
       , "--cpus"
       , show (containerCpus limits)
       , "--pids-limit"
       , show (containerPids limits)
       , "-v"
       , dir <> ":/w"
       , "-w"
       , "/w"
       ]
    <> concat [["-e", T.unpack (k <> "=" <> v)] | (k, v) <- envOf (networkProxyUrl network) phase]
    <> [T.unpack image, "sh", "-c", T.unpack command]
  where
    networkArg = case phase of
      Fetch -> T.unpack (networkFetch network)
      Test
        | T.null (networkTest network) -> "none"
        | otherwise -> T.unpack (networkTest network)
    hosts = case phase of
      Fetch -> []
      Test -> networkHosts network

-- | The arguments of @docker network create@ for one internal bridge: no
-- address on the host side of it, so nothing on the host can be reached
-- from the session, and nothing of the session from the host.
networkCreateArgs :: Text -> Text -> [String]
networkCreateArgs name subnet =
  [ "network"
  , "create"
  , "--driver"
  , "bridge"
  , "--internal"
  , "--subnet"
  , T.unpack subnet
  , "--opt"
  , "com.docker.network.bridge.inhibit_ipv4=true"
  , T.unpack name
  ]

-- | The arguments of @docker network rm@.
networkRemoveArgs :: Text -> [String]
networkRemoveArgs name = ["network", "rm", "-f", T.unpack name]

-- | Run one docker command with a time limit in seconds, its output and
-- error written to the log file, and say whether the time limit ended it. The exit code is 'Nothing' when docker itself could not run.
runDocker :: [String] -> Int -> FilePath -> IO (Maybe Int, Bool)
runDocker = runDockerWithEnv []

-- | 'runDocker' with variables added to docker's environment, which the
-- LocalNet's compose file reads.
--
-- The command's output goes straight into the log file, never through
-- this program's memory. A command still running at the time limit is
-- ended; the caller removes its container.
runDockerWithEnv :: [(Text, Text)] -> [String] -> Int -> FilePath -> IO (Maybe Int, Bool)
runDockerWithEnv environment args seconds logFile = do
  outcome <- try (withFile logFile WriteMode run)
  case outcome of
    Left (_ :: SomeException) -> pure (Nothing, False)
    Right result -> pure result
  where
    run logHandle = do
      current <- getEnvironment
      let added = [(T.unpack key, T.unpack value) | (key, value) <- environment]
          kept = filter ((`notElem` map fst added) . fst) current
          command =
            (proc "docker" args)
              { env = Just (kept <> added)
              , std_in = NoStream
              , std_out = UseHandle logHandle
              , std_err = UseHandle logHandle
              }
      withCreateProcess command $ \_ _ _ process -> do
        finished <- timeout (seconds * 1_000_000) (waitForProcess process)
        case finished of
          Just code -> pure (exitOf code, False)
          Nothing -> do
            terminateProcess process
            _ <- waitForProcess process
            pure (Just 124, True)
    exitOf = \case
      ExitSuccess -> Just 0
      ExitFailure n -> Just n

-- | The arguments of @docker rm@ that removes a container whatever its
-- state, with the volumes it made.
containerRemoveArgs :: Text -> [String]
containerRemoveArgs name = ["rm", "--force", "--volumes", T.unpack name]
