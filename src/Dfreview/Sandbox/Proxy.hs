-- | The egress proxy of one session: the hosts its runs may fetch from,
-- the Squid configuration that lets nothing else through, and the thin IO
-- that starts and stops the proxy container on the session's network.
-- "Dfreview.Sandbox.Proxy.Logs" reads what the proxy logs.
module Dfreview.Sandbox.Proxy
  ( HostGroups (..)
  , loadHostGroups
  , approvedHosts
  , squidConf
  , ProxyConfig (..)
  , withProxy
  ) where

import Control.Concurrent.Async (race)
import Control.Exception (IOException, bracket, try)
import Control.Monad (forM_)
import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.:))
import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Process (cmd)
import Dfreview.Sandbox.Docker (Commands (..), containerRemoveArgs, createWritableFolder, readLog, runDocker)
import Dfreview.Sandbox.Names (Labels, egressNetwork, labelArgs, resolvers, sliceName)
import Dfreview.Sandbox.Output (dockerError)
import Dfreview.Sandbox.Proxy.Logs (waitForTlsCheck)
import Dfreview.Text (plural)
import System.Directory (createDirectoryIfMissing, removeFile, removePathForcibly)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)

-- | The approved hosts of @sandbox/egress/approved-hosts.json@, by group.
newtype HostGroups = HostGroups (Map Text [Text])
  deriving stock (Eq, Show)

instance FromJSON HostGroups where
  parseJSON = withObject "approved hosts" $ \o -> do
    groups <- o .: "groups"
    pure (HostGroups (Map.map hostList (groups :: Map Text HostList)))
    where
      hostList (HostList hosts) = hosts

-- | One group of the file: why it exists, and the hosts it allows.
newtype HostList = HostList [Text]

instance FromJSON HostList where
  parseJSON = withObject "host group" $ \o -> HostList <$> o .: "hosts"

-- | The groups of approved hosts, from the repository's @sandbox/@ folder.
loadHostGroups :: FilePath -> IO HostGroups
loadHostGroups root = do
  let path = root </> "sandbox" </> "egress" </> "approved-hosts.json"
  bytes <- BS.readFile path
  case eitherDecodeStrict' bytes of
    Right groups -> pure groups
    Left err -> fail (path <> ": " <> err)

-- | The hosts one session's proxy allows: those of the groups its runs
-- need, each once, in order.
approvedHosts :: HostGroups -> [Text] -> [Text]
approvedHosts (HostGroups groups) wanted =
  Set.toList (Set.fromList (concat [hosts | (name, hosts) <- Map.toList groups, name `elem` wanted]))

-- | The session proxy's @squid.conf@, from the template in
-- @sandbox/egress/squid.conf@: the placeholders filled with the proxy's own
-- address, the session's subnet, and the resolvers of the host.
squidConf :: Text -> Text -> Text -> Text -> Text
squidConf template proxyIp subnet dns =
  T.replace "{{PROXY_IP}}" proxyIp (T.replace "{{RUN_NET}}" subnet (T.replace "{{DNS}}" dns template))

-- | One address of the approved list: a name, never an address or a group
-- of them, so a CONNECT to a bare IP is refused.
validHost :: Text -> Bool
validHost host =
  not (T.null host)
    && not (T.isPrefixOf "." host)
    && T.all (\c -> c `elem` (['a' .. 'z'] <> ['0' .. '9'] <> ".-")) (T.toLower host)

-- | Where one session's proxy lives and what it allows.
data ProxyConfig = ProxyConfig
  { proxyDir :: FilePath
  -- ^ The session's folder, where the generated configuration is kept.
  , proxyName :: Text
  -- ^ The proxy container's name.
  , proxyLabels :: Labels
  -- ^ The session the container belongs to.
  , proxyNetwork :: Text
  -- ^ The session's internal network.
  , proxyAddress :: Text
  -- ^ The proxy's own address on that network, where it listens.
  , proxySubnet :: Text
  -- ^ The session's subnet. Only clients from it may use the proxy.
  , proxyHosts :: [Text]
  -- ^ The hosts the proxy allows.
  , proxyImage :: Text
  -- ^ The proxy image, by its id.
  , proxyRuntime :: Text
  -- ^ The container runtime, gVisor's, which the proxy runs under too:
  -- it parses traffic from containers that run delivered code.
  , proxyLogDir :: FilePath
  -- ^ The folder where the proxy writes its logs, on the session's disk,
  -- whose size limits them.
  }
  deriving stock (Eq, Show)

-- | Run an action while the session's proxy is up. The proxy is started
-- before the action and removed after it, whether or not the action
-- fails. The action is given the proxy's URL.
--
-- The action runs only once Squid has started with the check of TLS names.
-- When the container ends first, or 'startSeconds' pass, 'Left' says so and
-- quotes the error in the container's output, since a Squid whose
-- certificate does not load stops at once and writes no cache log. It
-- quotes docker's own error when docker does not start the container.
withProxy :: Commands -> ProxyConfig -> (Text -> IO a) -> IO (Either Text a)
withProxy commands config action = bracket start stop $ \case
  Just refusal -> pure (Left ("docker could not start the proxy: " <> refusal))
  Nothing -> do
    started <- race (waitForTlsCheck (proxyLogDir config)) (runDocker commands ["wait", name] startSeconds "/dev/null")
    case started of
      Left () -> Right <$> action ("http://" <> proxyAddress config <> ":3128")
      Right (_, atLimit) -> do
        _ <- runDocker commands ["logs", name] 30 output
        said <- dockerError <$> readLog output
        let within = if atLimit then " within " <> plural startSeconds "second" else ""
        pure (Left ("the proxy did not start with the check of TLS names" <> within <> ": " <> said))
  where
    name = T.unpack (proxyName config)
    output = proxyOutput config
    start = do
      createDirectoryIfMissing True confDir
      createWritableFolder (proxyLogDir config)
      writeSquidConf config
      TIO.writeFile (confDir </> "approved-hosts.txt") (T.unlines (filter validHost (proxyHosts config)))
      makeCertificate commands confDir
      startProxy commands config
    stop _ = do
      _ <- runDocker commands (containerRemoveArgs (proxyName config)) 30 "/dev/null"
      removePathForcibly confDir
    confDir = proxyConfDir config

-- | How many seconds Squid has to start with the check of TLS names.
startSeconds :: Int
startSeconds = 30

-- | The folder mounted into the proxy container as its configuration.
proxyConfDir :: ProxyConfig -> FilePath
proxyConfDir config = proxyDir config </> "proxy-conf"

-- | Make the throwaway certificate and key that Squid needs before it will
-- inspect the server name of a TLS connection. Squid shows the certificate
-- only to a client whose connection it refuses, and nothing ever trusts
-- it. Both go into one file, @proxy.pem@, which the container's
-- unprivileged user must be able to read.
makeCertificate :: Commands -> FilePath -> IO ()
makeCertificate commands confDir = do
  _ <- commandsOutput commands (cmd "openssl" arguments)
  parts <- try (mapM BS.readFile [certificate, key])
  case parts of
    Left (_ :: IOException) -> pure ()
    Right contents -> do
      BS.writeFile combined (BS.concat contents)
      setFileMode combined 0o444
      forM_ [certificate, key] removeFile
  where
    certificate = confDir </> "proxy.crt"
    key = confDir </> "proxy.key"
    combined = confDir </> "proxy.pem"
    arguments =
      [ "req"
      , "-x509"
      , "-newkey"
      , "ec"
      , "-pkeyopt"
      , "ec_paramgen_curve:P-256"
      , "-nodes"
      , "-days"
      , "1"
      , "-subj"
      , "/CN=dfreview-proxy"
      , "-keyout"
      , key
      , "-out"
      , certificate
      ]

-- | Write the session's @squid.conf@ from the template in the bot's
-- repository.
writeSquidConf :: ProxyConfig -> IO ()
writeSquidConf config = do
  root <- fromMaybe "." <$> lookupEnv "DFREVIEW_ROOT"
  template <- TIO.readFile (root </> "sandbox" </> "egress" </> "squid.conf")
  dns <- resolvers
  TIO.writeFile
    (proxyConfDir config </> "squid.conf")
    (squidConf template (proxyAddress config) (proxySubnet config) (T.unwords dns))

-- | The arguments of @docker create@ for the proxy container. It is
-- created on the egress network, the only network with a route to the
-- internet. It runs under gVisor, its file system is read-only, it has no
-- capabilities, it runs as @nobody@, and it gets a small share of the
-- host's resources.
proxyCreateArgs :: ProxyConfig -> [String]
proxyCreateArgs config =
  concat
    [ ["create", "--name", T.unpack (proxyName config)]
    , ["--runtime", T.unpack (proxyRuntime config)]
    , labelArgs (proxyLabels config) "proxy"
    , ["--cgroup-parent", T.unpack sliceName]
    , ["--network", T.unpack egressNetwork]
    , ["--read-only", "--tmpfs", "/tmp:rw,nosuid,nodev,size=64m"]
    , ["-v", proxyLogDir config <> ":/var/log/squid"]
    , ["--tmpfs", "/var/cache/squid:rw,nosuid,nodev,size=64m"]
    , ["--cap-drop", "ALL", "--security-opt", "no-new-privileges", "--user", "65534:65534"]
    , ["--cpus", "1", "--memory", "512m", "--memory-swap", "512m", "--pids-limit", "256"]
    , ["-v", proxyConfDir config <> ":/etc/dfreview/squid:ro"]
    , [T.unpack (proxyImage config)]
    ]

-- | Create the proxy on the egress network, connect it to the session's
-- network at its fixed address, and start it. Squid listens on that
-- address only, so the container must be on both networks before it
-- starts. The first of these commands that fails ends the start, and the
-- result is then docker's error.
startProxy :: Commands -> ProxyConfig -> IO (Maybe Text)
startProxy commands config = go [proxyCreateArgs config, connect, ["start", name]]
  where
    name = T.unpack (proxyName config)
    connect = ["network", "connect", "--ip", T.unpack (proxyAddress config), T.unpack (proxyNetwork config), name]
    go [] = pure Nothing
    go (args : rest) = do
      (code, _) <- runDocker commands args 30 (proxyOutput config)
      if code == Just 0 then go rest else Just . dockerError <$> readLog (proxyOutput config)

-- | The file that holds what docker last printed about the proxy.
proxyOutput :: ProxyConfig -> FilePath
proxyOutput config = proxyDir config </> "proxy-output.log"
