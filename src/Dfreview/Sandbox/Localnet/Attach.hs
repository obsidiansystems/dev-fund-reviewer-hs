-- | Making a started LocalNet usable by a run, without putting the run on
-- LocalNet's own network.
--
-- A run that needs a node joins the session's /run network/, a second
-- internal network. Of LocalNet's containers only canton, splice and
-- nginx join it, at fixed addresses. Postgres and the web UIs stay on
-- LocalNet's own network, where no run can reach them.
--
-- Before any code of a delivery runs there, two containers of the run
-- image run on the run network under gVisor:
--
-- * the probe (@sandbox\/localnet\/probe.sh@), which checks that the three
--   services answer and that Postgres, the host and the internet do not;
-- * provisioning (@provision.sh@), which creates the test parties, gives
--   Canton Coin to those with a wallet and uploads the licensing package of
--   cn-quickstart.
--
-- The run then gets a folder, mounted read-only, with @localnet.env@ and
-- the script that forwards its loopback ports to the three services
-- (@forwarders.sh@). gVisor keeps loopback inside each sandbox, so
-- @localhost:3901@ reaches LocalNet only through such a forwarder.
module Dfreview.Sandbox.Localnet.Attach
  ( AttachConfig (..)
  , Attached (..)
  , attachLocalnet
  , runServices
  , runHosts
  , loopbackNames
  , connectArgs
  , helperArgs
  , probeProblem
  , routeSource
  , localnetPrelude
  ) where

import Control.Exception (finally)
import Control.Monad (forM_)
import Data.Char (isDigit)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime)
import Dfreview.Process (cmd)
import Dfreview.Sandbox.Docker (Commands (..), InternalNetwork (..), containerRemoveArgs, inTime, readLog, runDocker, windowEnded)
import Dfreview.Sandbox.Localnet.Provision (Provisioned, localnetEnv, parseProvision, provisionEnv)
import Dfreview.Sandbox.Names (Labels, labelArgs, projectFilter, sliceName)
import Dfreview.Steps (andThen, orWhy)
import System.Directory (copyFile, createDirectoryIfMissing)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)

-- | What attaching needs to know about the session and its LocalNet.
data AttachConfig = AttachConfig
  { attachProject :: Text
  -- ^ LocalNet's compose project, which is also the name of its own network.
  , attachRunNetwork :: InternalNetwork
  -- ^ The run network, which the session has created.
  , attachVersion :: Text
  -- ^ The Splice version that runs.
  , attachContainerPrefix :: Text
  -- ^ What the names of the probe and provisioning containers start with.
  , attachLabels :: Labels
  , attachRuntime :: Text
  -- ^ The gVisor runtime of the session.
  , attachImage :: Text
  -- ^ The run image, by its id.
  , attachScripts :: FilePath
  -- ^ The folder of the bot's repository that holds the three scripts.
  , attachWork :: FilePath
  -- ^ A folder on the session's disk for the scripts and @localnet.env@.
  , attachLogDir :: FilePath
  -- ^ Where the probe's and the provisioning's output is kept.
  }
  deriving stock (Eq, Show)

-- | A LocalNet that a run can use.
data Attached = Attached
  { attachedNetwork :: Text
  -- ^ The run network.
  , attachedHosts :: [(Text, Text)]
  -- ^ The host entries of a run on it.
  , attachedDir :: FilePath
  -- ^ The folder a run mounts at @\/dfr\/localnet@.
  }
  deriving stock (Eq, Show)

-- | The host entries of a container on the run network with the given
-- @\/24@ subnet: the three services at their fixed addresses, and the
-- names LocalNet's own documentation uses, which the forwarders serve on
-- loopback. 'Nothing' for a subnet that is not a @\/24@.
runHosts :: Text -> Maybe [(Text, Text)]
runHosts subnet = do
  base <- T.stripSuffix ".0/24" subnet
  pure
    ( [("canton", base <> ".11"), ("splice", base <> ".12"), ("nginx", base <> ".13")]
        <> [ (name <> ".localhost", "127.0.0.1")
           | name <- loopbackNames
           ]
    )

-- | The names of 'runHosts' on loopback, each without its @.localhost@.
loopbackNames :: [Text]
loopbackNames = ["wallet", "scan", "sv", "ans", "json-ledger-api", "grpc-ledger-api", "canton"]

-- | The services that join the run network.
runServices :: [Text]
runServices = ["canton", "splice", "nginx"]

-- | The arguments of @docker network connect@ that puts a container on a
-- network at a fixed address.
connectArgs :: Text -> Text -> Text -> [String]
connectArgs network address container =
  ["network", "connect", "--ip", T.unpack address, T.unpack network, T.unpack container]

-- | The arguments of @docker run@ for the probe or the provisioning: a
-- container of the run image on the run network, under the session's
-- runtime, with the same isolation as a run and small limits. The scripts
-- are mounted read-only at @\/dfr\/bin@.
helperArgs :: AttachConfig -> [(Text, Text)] -> Text -> [Text] -> [String]
helperArgs config hosts role command =
  concat
    [ ["run", "--name", T.unpack (helperName config role)]
    , ["--runtime", T.unpack (attachRuntime config)]
    , ["--log-driver", "none"]
    , labelArgs (attachLabels config) ("localnet-" <> role)
    , ["--cgroup-parent", T.unpack sliceName]
    , ["--network", T.unpack (internalName (attachRunNetwork config))]
    , concat [["--add-host", T.unpack (host <> ":" <> address)] | (host, address) <- hosts]
    , ["--cap-drop", "ALL", "--security-opt", "no-new-privileges", "--user", "1000:1000", "--read-only"]
    , ["--tmpfs", "/tmp:rw,nosuid,nodev,size=64m"]
    , ["--memory", "1g", "--memory-swap", "1g", "--cpus", "2", "--pids-limit", "512"]
    , ["-v", binDir config <> ":/dfr/bin:ro"]
    , concat [["-e", T.unpack (name <> "=" <> value)] | (name, value) <- provisionEnv]
    , [T.unpack (attachImage config), "bash"]
    , map T.unpack command
    ]

helperName :: AttachConfig -> Text -> Text
helperName config role = attachContainerPrefix config <> "-ln-" <> role

binDir, runDir :: AttachConfig -> FilePath
binDir config = attachWork config </> "bin"
runDir config = attachWork config </> "run"

-- | Why the probe's result does not allow a run on the network, or
-- 'Nothing' when every check passed. The probe prints one line for each
-- check, starting with @ok@ or @FAIL@.
probeProblem :: Maybe Int -> Text -> Maybe Text
probeProblem code out
  | line : _ <- failed = Just ("the probe from the run network failed: " <> T.take 200 (T.drop 5 line))
  | null passed = Just ("the probe from the run network made no check: " <> lastLine)
  | code /= Just 0 = Just ("the probe from the run network did not end cleanly: " <> lastLine)
  | otherwise = Nothing
  where
    rows = filter (not . T.null) (map T.strip (T.lines out))
    failed = filter ("FAIL " `T.isPrefixOf`) rows
    passed = filter ("ok " `T.isPrefixOf`) rows
    lastLine = case reverse rows of
      row : _ -> T.take 200 row
      [] -> "it printed nothing"

-- | The host's own address, from what @ip -4 route get@ prints. The probe
-- checks that a run cannot reach it.
routeSource :: Text -> Maybe Text
routeSource printed = case dropWhile (/= "src") (T.words printed) of
  _ : address : _ | ipv4 address -> Just address
  _ -> Nothing

ipv4 :: Text -> Bool
ipv4 address = case T.splitOn "." address of
  parts@[_, _, _, _] -> all (\part -> not (T.null part) && T.length part <= 3 && T.all isDigit part) parts
  _ -> False

-- | What a run on LocalNet does before its own commands: start the
-- loopback forwarders, and export the variables of @localnet.env@.
localnetPrelude :: Text
localnetPrelude = "sh /dfr/localnet/forwarders.sh && set -a && . /dfr/localnet/localnet.env && set +a"

-- | Put the three services on the run network, check the network from
-- inside, create the test parties, and write what a run reads. 'Left'
-- says why no run may use this LocalNet. Joining the run network, the
-- probe and provisioning wait no longer than the session's end, and none of
-- them starts after it.
attachLocalnet :: Commands -> UTCTime -> AttachConfig -> IO (Either Text Attached)
attachLocalnet commands end config = case runHosts (internalSubnet network) of
  Nothing -> pure (Left "the run network's subnet is not one the session numbers")
  Just hosts ->
    internalProblem [attachProject config, internalName network] `andThen` \() ->
      connectServices hosts `andThen` \() ->
        postgresAddress `andThen` \postgres ->
          orWhy "the scripts that check it could not be copied" prepareScripts `andThen` \() ->
            runProbe hosts postgres `andThen` \() ->
              runProvision hosts `andThen` \provisioned ->
                orWhy "the files that a run on it reads could not be written" (writeRunDir provisioned) `andThen` \() ->
                  pure (Right Attached{attachedNetwork = internalName network, attachedHosts = hosts, attachedDir = runDir config})
  where
    network = attachRunNetwork config

    -- Docker ignores a network option it does not know, so the options
    -- are read back: both networks must have no route out and give the
    -- host no address on their bridge.
    internalProblem names = do
      answers <- mapM (\name -> (,) name <$> commandsOutput commands (cmd "docker" ["network", "inspect", "-f", inspectFormat, T.unpack name])) names
      pure $ case [name | (name, answer) <- answers, answer /= Just "true true"] of
        [] -> Right ()
        name : _ -> Left ("the network " <> name <> " is not internal with no host address on its bridge")
    inspectFormat = "{{.Internal}} {{index .Options \"com.docker.network.bridge.inhibit_ipv4\"}}"

    containerOf service =
      commandsOutput commands . cmd "docker" $
        ["ps", "-q"] <> projectFilter (attachProject config) <> ["--filter", "label=com.docker.compose.service=" <> T.unpack service]

    connectServices hosts = go runServices
      where
        go [] = pure (Right ())
        go (service : rest) = do
          found <- containerOf service
          case (found, lookup service hosts) of
            (Just container, Just address) | singleId container -> inTime end 60 late $ \seconds -> do
              (code, _) <- runDocker commands (connectArgs (internalName network) address container) seconds "/dev/null"
              if code == Just 0 then go rest else pure (Left (service <> " could not join the run network"))
            _ -> pure (Left ("LocalNet has no " <> service <> " container"))

    -- The probe checks that Postgres cannot be reached at its own
    -- address, so the address must be known.
    postgresAddress = do
      found <- containerOf "postgres"
      case found of
        Just container | singleId container -> do
          let format = "{{(index .NetworkSettings.Networks \"" <> T.unpack (attachProject config) <> "\").IPAddress}}"
          address <- commandsOutput commands (cmd "docker" ["inspect", "-f", format, T.unpack container])
          pure $ case address of
            Just found' | ipv4 found' -> Right found'
            _ -> Left "the address of LocalNet's Postgres could not be read"
        _ -> pure (Left "LocalNet has no postgres container")

    prepareScripts = do
      createDirectoryIfMissing True (binDir config)
      forM_ ["probe.sh", "provision.sh"] $ \script -> do
        copyFile (attachScripts config </> script) (binDir config </> script)
        setFileMode (binDir config </> script) 0o755
      setFileMode (binDir config) 0o755

    -- The probe checks that the host cannot be reached at its own address,
    -- so that address must be known too.
    runProbe hosts postgres = do
      route <- commandsOutput commands (cmd "ip" ["-4", "route", "get", "1.1.1.1"])
      -- a /24, since runHosts takes no other
      let gateway = T.replace ".0/24" ".1" (internalSubnet network)
      case route >>= routeSource of
        Nothing -> pure (Left "the host's own address could not be read")
        Just hostAddress ->
          helper hosts "probe" ["/dfr/bin/probe.sh", postgres, gateway, hostAddress] 120 `andThen` \(code, out) ->
            pure (maybe (Right ()) Left (probeProblem code out))

    runProvision hosts =
      helper hosts "provision" ["/dfr/bin/provision.sh"] 360 `andThen` \(code, out) ->
        pure $ case parseProvision out of
          Left why -> Left why
          Right provisioned
            | code == Just 0 -> Right provisioned
            | otherwise -> Left "provisioning did not end cleanly"

    -- One helper container: its output is kept as a log of the session,
    -- and the container is removed whatever became of it.
    helper hosts role command limit = inTime end limit late $ \seconds -> do
      let logFile = attachLogDir config </> ("localnet-" <> T.unpack role <> ".log")
      (code, _) <-
        runDocker commands (helperArgs config hosts role command) seconds logFile
          `finally` runDocker commands (containerRemoveArgs (helperName config role)) 60 "/dev/null"
      out <- readLog logFile
      pure (Right (code, out))

    late = windowEnded <> " before it was ready"

    writeRunDir :: Provisioned -> IO ()
    writeRunDir provisioned = do
      createDirectoryIfMissing True (runDir config)
      TIO.writeFile (runDir config </> "localnet.env") (localnetEnv (attachVersion config) provisioned)
      copyFile (attachScripts config </> "forwarders.sh") (runDir config </> "forwarders.sh")
      setFileMode (runDir config </> "localnet.env") 0o644
      setFileMode (runDir config </> "forwarders.sh") 0o755
      setFileMode (runDir config) 0o755

-- | A container id as @docker ps -q@ prints one: one word, so exactly one
-- container matched.
singleId :: Text -> Bool
singleId found = not (T.null found) && length (T.words found) == 1
