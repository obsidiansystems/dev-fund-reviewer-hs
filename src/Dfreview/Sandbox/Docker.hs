-- | The docker command line of one run, and the networks a session makes.
-- Each phase of a run is an unprivileged container under the gVisor runtime.
-- Phase 1 reaches the internet only through the session's proxy. The build of
-- the packages, where a run has one, has no network at all, and phase 2 has
-- none either, unless it runs on the review's LocalNet.
module Dfreview.Sandbox.Docker
  ( Phase (..)
  , phaseName
  , NetworkPlan (..)
  , Container (..)
  , containerArgs
  , phaseCommand
  , InternalNetwork (..)
  , networkCreateArgs
  , networkRemoveArgs
  , containerRemoveArgs
  , createWritableFolder
  , runtimeName
  , runtimeRefusal
  , Commands (..)
  , hostCommands
  , stepSeconds
  , inTime
  , windowEnded
  , runDocker
  , runDockerWithEnv
  , logCapBytes
  , runDockerCapped
  , endOrKill
  , runOrKill
  , copyCapped
  , readLog
  ) where

import Control.Concurrent.Async (wait, withAsync)
import Control.Exception (SomeException, try)
import Control.Monad (void, when)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Dfreview.Config.Limits (ContainerLimits (..))
import Dfreview.Process (Cmd, output)
import Dfreview.Sandbox.Names (Labels, labelArgs, sliceName)
import Dfreview.Text (plural)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (Handle, IOMode (..), hClose, hPutStrLn, stderr, withFile)
import System.Posix.Files (setFileMode)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createPipe, getPid, proc, terminateProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)

-- | The containers of one run: phase 1, then for some plans the build of the
-- packages that it downloaded or of the project's own, then phase 2.
data Phase = Fetch | Packages | Test
  deriving stock (Eq, Show)

-- | The phase as container names and labels spell it.
phaseName :: Phase -> Text
phaseName = \case
  Fetch -> "fetch"
  Packages -> "packages"
  Test -> "test"

-- | The networks one run uses. Phase 1 fetches on the session's network,
-- through the proxy at 'networkProxyUrl'. Phase 2 has no network
-- ('networkTest' is empty) unless it runs on the session's LocalNet run
-- network, whose services the run's host entries name.
data NetworkPlan = NetworkPlan
  { networkFetch :: Text
  -- ^ The session's internal network, where the proxy is.
  , networkTest :: Text
  -- ^ The LocalNet run network; empty when phase 2 runs with no network.
  , networkProxyUrl :: Text
  -- ^ The proxy's address on the session's network.
  , networkHosts :: [(Text, Text)]
  -- ^ The name and address of each @--add-host@.
  , networkLocalnetDir :: Maybe FilePath
  -- ^ The folder with @localnet.env@ and the loopback forwarders, which
  -- phase 2 on LocalNet mounts read-only at @\/dfr\/localnet@.
  }
  deriving stock (Eq, Show)

-- | The name of the container runtime, from @DFREVIEW_RUNTIME@; @runsc@
-- (gVisor) when the variable is not set.
runtimeName :: IO Text
runtimeName = maybe "runsc" T.pack <$> lookupEnv "DFREVIEW_RUNTIME"

-- | Why a runtime may not run delivered code, or 'Nothing' when it is
-- gVisor's: @runsc@, or one registered as @runsc-\<name\>@ such as the
-- KVM platform's. Any other runtime, @runc@ included, would run a team's
-- code with only the host's kernel between it and the host.
runtimeRefusal :: Text -> Maybe Text
runtimeRefusal runtime
  | runtime == "runsc" || "runsc-" `T.isPrefixOf` runtime = Nothing
  | otherwise = Just ("the container runtime " <> runtime <> " is not gVisor's, and only gVisor may run delivered code")

-- | The last step of phase 2 prints how much space @\/tmp@ has left, by
-- which 'Dfreview.Sandbox.Output.classify' tells that a run filled it.
tmpFree :: Text
tmpFree = "printf '\\n[dfreview] /tmp has %s free\\n' \"$(/bin/stat -f -c '%a of %b blocks' /tmp 2>/dev/null)\""

-- | What a phase's container runs. Phase 2 also prints, after the planned
-- command, how much space @\/tmp@ has left, and then ends with the planned
-- command's own exit code.
phaseCommand :: Text -> Phase -> Text
phaseCommand command phase = case phase of
  Fetch -> command
  Packages -> command
  Test -> command <> "; dfr_exit=$?; " <> tmpFree <> "; exit $dfr_exit"

-- | The environment variables that are the same in every phase.
commonEnv :: [(Text, Text)]
commonEnv =
  [ ("HOME", "/w/home")
  , ("CI", "1")
  , ("GIT_TERMINAL_PROMPT", "0")
  , -- corepack runs the manager the plan picked, whatever packageManager names, and leaves package.json as delivered
    ("COREPACK_ENABLE_STRICT", "0")
  , ("COREPACK_ENABLE_AUTO_PIN", "0")
  , -- phase 2 runs the Yarn that corepack gave phase 1, not the file of the repository that yarnPath in .yarnrc.yml names
    ("YARN_IGNORE_PATH", "1")
  , -- the same Yarn cache in both phases, though only phase 2 has .yarnrc.yml, which can name another
    ("YARN_ENABLE_GLOBAL_CACHE", "false")
  , ("YARN_CACHE_FOLDER", "/w/yarn-cache")
  , -- the telemetry host is not an approved package source
    ("YARN_ENABLE_TELEMETRY", "0")
  ]

-- | The environment variables of a phase. In phase 1 they point every tool
-- at the session's proxy; a tool that ignores them fails to connect, since
-- the network has no other route out. The proxy lets only https through, so
-- git reads GitHub's ssh addresses, by which a project may name a public
-- package, as https. After phase 1 they tell the tools that there is no
-- network.
envOf :: Text -> Phase -> [(Text, Text)]
envOf proxyUrl phase = commonEnv <> proxyVars
  where
    overHttps = "url.https://github.com/.insteadOf"
    proxyVars = case phase of
      Fetch ->
        [ ("HTTPS_PROXY", proxyUrl)
        , ("https_proxy", proxyUrl)
        , ("HTTP_PROXY", proxyUrl)
        , ("http_proxy", proxyUrl)
        , ("NO_PROXY", "localhost,127.0.0.1,::1")
        , ("no_proxy", "localhost,127.0.0.1,::1")
        , -- corepack downloads pnpm and Yarn with Node's own fetch, which reads the proxy variables only when this is set
          ("NODE_USE_ENV_PROXY", "1")
        , -- Yarn 2 and later read the proxy only from their own setting
          ("YARN_HTTPS_PROXY", proxyUrl)
        , ("GIT_CONFIG_COUNT", "2")
        , ("GIT_CONFIG_KEY_0", overHttps)
        , ("GIT_CONFIG_VALUE_0", "ssh://git@github.com/")
        , ("GIT_CONFIG_KEY_1", overHttps)
        , ("GIT_CONFIG_VALUE_1", "git@github.com:")
        , -- cargo's own git library reads none of the five variables above, so cargo fetches with git
          ("CARGO_NET_GIT_FETCH_WITH_CLI", "true")
        ]
      _ -> [("COREPACK_ENABLE_NETWORK", "0"), ("CARGO_NET_OFFLINE", "true"), ("npm_config_offline", "true")]

-- | One phase's container.
data Container = Container
  { containerName :: Text
  , containerImage :: Text
  -- ^ The run image, by its id.
  , containerRuntime :: Text
  , containerLabels :: Labels
  -- ^ The session the container belongs to.
  , containerDir :: FilePath
  -- ^ The run's folder on the session's disk, mounted at @\/w@.
  , containerPhase :: Phase
  , containerCommand :: Text
  -- ^ What the container's shell runs.
  , containerNetwork :: NetworkPlan
  }
  deriving stock (Eq, Show)

-- | The arguments of @docker run@ for one phase of a run.
--
-- There is no @--rm@: the caller removes the container after it has read
-- how it ended. There is no Docker log either; the container's output goes
-- to the run's own log file.
containerArgs :: ContainerLimits -> Container -> [String]
containerArgs limits container =
  concat
    [ ["run", "--name", T.unpack (containerName container)]
    , ["--runtime", T.unpack (containerRuntime container)]
    , ["--log-driver", "none"]
    , labelArgs (containerLabels container) (phaseName phase)
    , ["--cgroup-parent", T.unpack sliceName]
    , ["--network", networkArg]
    , concat [["--add-host", T.unpack (host <> ":" <> ip)] | (host, ip) <- hosts]
    , ["--cap-drop", "ALL", "--security-opt", "no-new-privileges", "--user", "1000:1000", "--read-only"]
    , ["--tmpfs", "/tmp:rw,exec,nosuid,nodev,size=" <> show (containerTmpGiB limits) <> "g,mode=1777"]
    , ["--memory", show (containerMemoryGiB limits) <> "g"]
    , ["--memory-swap", show (containerMemoryGiB limits) <> "g"]
    , ["--cpus", cpus]
    , -- for a tool that would start as many jobs as the machine has processors
      ["-e", "DFR_CPUS=" <> cpus]
    , ["--pids-limit", show (containerPids limits)]
    , ["-v", containerDir container <> ":/w", "-w", "/w"]
    , concat [["-v", dir <> ":/dfr/localnet:ro", "-e", "LOCALNET_ENV_FILE=/dfr/localnet/localnet.env"] | Just dir <- [localnetDir]]
    , concat [["-e", T.unpack (k <> "=" <> v)] | (k, v) <- envOf (networkProxyUrl network) phase]
    , [T.unpack (containerImage container), "sh", "-c", T.unpack (containerCommand container)]
    ]
  where
    cpus = show (containerCpus limits)
    phase = containerPhase container
    network = containerNetwork container
    networkArg = case phase of
      Fetch -> T.unpack (networkFetch network)
      Packages -> "none"
      Test -> if T.null localnet then "none" else T.unpack localnet
    localnet = networkTest network
    -- only phase 2 reaches a LocalNet
    (hosts, localnetDir)
      | phase == Test = (networkHosts network, networkLocalnetDir network)
      | otherwise = ([], Nothing)

-- | One internal network of a session.
data InternalNetwork = InternalNetwork
  { internalName :: Text
  , internalBridge :: Text
  -- ^ The name of its Linux bridge, which the host check looks for.
  , internalSubnet :: Text
  , internalIpRange :: Maybe Text
  -- ^ The part of the subnet Docker gives addresses from by itself, when
  -- the rest is kept for fixed addresses.
  , internalRole :: Text
  -- ^ What the network is for, as its label says: @session@, @localnet@
  -- or @localnet-run@.
  }
  deriving stock (Eq, Show)

-- | The arguments of @docker network create@ for an internal bridge.
-- @--internal@ gives the network no route out. @inhibit_ipv4@ gives the
-- host no address on the bridge, so a container cannot reach the host
-- through it and the host cannot reach the container.
networkCreateArgs :: Labels -> InternalNetwork -> [String]
networkCreateArgs labels network =
  concat
    [ ["network", "create", "--driver", "bridge", "--internal"]
    , ["--subnet", T.unpack (internalSubnet network)]
    , concat [["--ip-range", T.unpack range] | Just range <- [internalIpRange network]]
    , ["--opt", "com.docker.network.bridge.name=" <> T.unpack (internalBridge network)]
    , ["--opt", "com.docker.network.bridge.inhibit_ipv4=true"]
    , labelArgs labels (internalRole network)
    , [T.unpack (internalName network)]
    ]

-- | The arguments of @docker network rm@.
networkRemoveArgs :: Text -> [String]
networkRemoveArgs name = ["network", "rm", "-f", T.unpack name]

-- | The arguments of @docker rm@ that removes a container whatever its
-- state, with the volumes it made.
containerRemoveArgs :: Text -> [String]
containerRemoveArgs name = ["rm", "--force", "--volumes", T.unpack name]

-- | Make a folder that a container's unprivileged user can write to.
createWritableFolder :: FilePath -> IO ()
createWritableFolder path = do
  createDirectoryIfMissing True path
  setFileMode path 0o777

-- | The commands a session runs on its host, apart from those of its disk,
-- which "Dfreview.Sandbox.Disk" runs itself. Tests give a stand-in for them.
data Commands = Commands
  { commandsDocker :: Int -> [(Text, Text)] -> [String] -> Int -> FilePath -> IO (Maybe Int, Bool)
  -- ^ One docker command, as 'runDockerCapped' runs it.
  , commandsOutput :: Cmd -> IO (Maybe Text)
  -- ^ What a short command printed, when it exited 0.
  }

-- | The commands as a session outside the tests runs them.
hostCommands :: Commands
hostCommands = Commands{commandsDocker = runDockerCapped, commandsOutput = output}

-- | The time limit in seconds of a step that starts at @now@: its own
-- limit, cut to the time left before the session's @end@. 'Nothing' once
-- the session has ended, since no step starts after that.
stepSeconds :: UTCTime -> UTCTime -> Int -> Maybe Int
stepSeconds end now seconds
  | now >= end = Nothing
  | otherwise = Just (min seconds (ceiling (diffUTCTime end now)))

-- | Run a step with the seconds it may take: its own limit, cut to the
-- session's end by 'stepSeconds'. After the end the step does not start,
-- and 'Left' gives this reason.
inTime :: UTCTime -> Int -> Text -> (Int -> IO (Either Text a)) -> IO (Either Text a)
inTime end limit late step = do
  now <- getCurrentTime
  maybe (pure (Left late)) step (stepSeconds end now limit)

-- | The first words of the reason why a step after the session's end does
-- not start.
windowEnded :: Text
windowEnded = "the review's run window ended"

-- | Run one docker command with a time limit in seconds. Its output and
-- errors are written to the log file, at most 'logCapBytes' of them. The
-- result is the exit code, which is 'Nothing' when docker itself could
-- not be run, and whether the time limit ended the command.
runDocker :: Commands -> [String] -> Int -> FilePath -> IO (Maybe Int, Bool)
runDocker commands = runDockerWithEnv commands []

-- | The most bytes of a host command's output that reach its log file.
-- The rest is read and dropped. A run's own phases use the container
-- limit of @config/limits.json@ instead ('runDockerCapped').
logCapBytes :: Int
logCapBytes = 16 * 1024 * 1024

-- | 'runDocker' with variables added to docker's environment, which the
-- LocalNet's compose file reads.
runDockerWithEnv :: Commands -> [(Text, Text)] -> [String] -> Int -> FilePath -> IO (Maybe Int, Bool)
runDockerWithEnv commands = commandsDocker commands logCapBytes

-- | The result of a command that its time limit ended: exit code 124, as in
-- 'Dfreview.Process.run', and that the limit ended it.
atTimeLimit :: (Maybe Int, Bool)
atTimeLimit = (Just 124, True)

-- | 'runDockerWithEnv' with the most bytes of output its log keeps.
--
-- The command's output and errors share one pipe, which a second thread
-- copies into the log file up to the cap, so they never collect in this
-- program's memory and a build that prints without end cannot fill the
-- disk before its time limit. A command that is still running at the
-- time limit is asked to end, and killed when it has not ended 30 seconds
-- later ('endOrKill'). The caller removes the container.
runDockerCapped :: Int -> [(Text, Text)] -> [String] -> Int -> FilePath -> IO (Maybe Int, Bool)
runDockerCapped cap environment args seconds logFile = do
  outcome <- try (withFile logFile WriteMode run)
  case outcome of
    Left (_ :: SomeException) -> pure (Nothing, False)
    Right result -> pure result
  where
    run logHandle = do
      current <- getEnvironment
      (readEnd, writeEnd) <- createPipe
      let added = [(T.unpack key, T.unpack value) | (key, value) <- environment]
          kept = filter ((`notElem` map fst added) . fst) current
          command =
            (proc "docker" args)
              { env = Just (kept <> added)
              , std_in = NoStream
              , std_out = UseHandle writeEnd
              , std_err = UseHandle writeEnd
              }
      withAsync (copyCapped cap readEnd logHandle) $ \copier -> do
        result <- withCreateProcess command $ \_ _ _ process -> do
          -- the child has its own copy; ours must close for the copier to see the end
          hClose writeEnd
          finished <- timeout (seconds * 1_000_000) (waitForProcess process)
          case finished of
            Just code -> pure (exitOf code, False)
            Nothing -> do
              endOrKill 30 (unwords (take 1 args)) process
              pure atTimeLimit
        wait copier
        pure result
    exitOf = \case
      ExitSuccess -> Just 0
      ExitFailure n -> Just n

-- | Ask a docker command that reached its time limit to end, and kill it
-- when it has not ended after this many seconds: a @docker run@ waits for
-- its container, which may not stop. A kill is said on stderr with the
-- command's name.
endOrKill :: Int -> String -> ProcessHandle -> IO ()
endOrKill grace command process = do
  terminateProcess process
  ended <- timeout (grace * 1_000_000) (waitForProcess process)
  when (isNothing ended) $ do
    hPutStrLn stderr ("dfreview: docker " <> command <> " has not ended " <> T.unpack (plural grace "second") <> " after its time limit and is killed")
    getPid process >>= mapM_ (signalProcess sigKILL)
    void (waitForProcess process)

-- | Run a container in the foreground, as 'commandsDocker' does, and kill
-- it once it outlives its time limit in seconds. Docker cannot kill a
-- container that it has not started yet, so the kill is sent again each
-- second until the container's @docker run@ has ended, which
-- 'runDockerCapped' makes sure of within 30 seconds of the limit. The
-- result is the exit code, 124 when the time limit ended the container,
-- and whether it did.
runOrKill :: Commands -> ContainerLimits -> Container -> Int -> FilePath -> IO (Maybe Int, Bool)
runOrKill commands limits container seconds logFile =
  withAsync (commandsDocker commands logCap [] (containerArgs limits container) seconds logFile) $ \running -> do
    finished <- timeout (seconds * 1_000_000) (wait running)
    case finished of
      Just result -> pure result
      Nothing -> killUntilEnded running >> pure atTimeLimit
  where
    logCap = containerLogMiB limits * 1024 * 1024
    name = T.unpack (containerName container)
    killUntilEnded running = do
      _ <- runDocker commands ["kill", name] 30 "/dev/null"
      ended <- timeout 1_000_000 (wait running)
      when (isNothing ended) $ do
        hPutStrLn stderr ("dfreview: " <> name <> " has not ended after docker kill, which is sent again")
        killUntilEnded running

-- | Copy a pipe into a file until the pipe ends, keeping the first @cap@
-- bytes and a line that says the rest was dropped.
copyCapped :: Int -> Handle -> Handle -> IO ()
copyCapped cap from to = go 0 >> hClose from
  where
    go written = do
      chunk <- BS.hGetSome from 65536
      if BS.null chunk
        then pure ()
        else do
          let room = max 0 (cap - written)
          BS.hPut to (BS.take room chunk)
          when (written < cap && BS.length chunk > room) $ BS.hPut to (BC.pack ("\n[dfreview] the log was cut at " <> show cap <> " bytes\n"))
          go (written + BS.length chunk)

-- | What a docker command printed, read back from its log file, which was
-- cut at its cap while it was written. Bytes that are not UTF-8 become
-- U+FFFD, since a cut or a binary can leave them. Empty when the file is
-- not there.
readLog :: FilePath -> IO Text
readLog path = do
  present <- doesFileExist path
  if present then TE.decodeUtf8Lenient <$> BS.readFile path else pure ""
