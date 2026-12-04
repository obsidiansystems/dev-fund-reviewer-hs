-- | The egress proxy of one session: the hosts its runs may fetch from,
-- the Squid configuration that lets nothing else through, and the thin IO
-- that starts and stops the proxy container on the session's network.
module Dfreview.Sandbox.Proxy
  ( HostGroups (..)
  , loadHostGroups
  , approvedHosts
  , ecosystemsOf
  , squidConf
  , ProxyConfig (..)
  , withProxy
  ) where

import Control.Exception (SomeException, bracket, try)
import Control.Monad (when)
import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.:))
import Data.ByteString qualified as BS
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Sandbox.Docker (runDocker)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (lookupEnv)
import System.Exit (ExitCode)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import System.Process (proc, readCreateProcessWithExitCode)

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

-- | The ecosystems one planned run's fetch reaches, read from the commands
-- its planner wrote. The proxy allows the hosts of these groups and no
-- others.
ecosystemsOf :: Text -> [Text]
ecosystemsOf fetch =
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

-- | The hosts one session's proxy allows: the groups its runs need, sorted,
-- with no address and no group left out because another named it.
approvedHosts :: HostGroups -> [Text] -> [Text]
approvedHosts (HostGroups groups) wanted = sort (Map.foldrWithKey keep [] groups)
  where
    keep name hosts acc = if name `elem` wanted then acc <> hosts else acc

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
  -- ^ Where the session keeps the generated configuration.
  , proxyName :: Text
  -- ^ The proxy container's name.
  , proxyNetwork :: Text
  -- ^ The session's internal network.
  , proxyAddress :: Text
  -- ^ The proxy's own address on it, where it listens.
  , proxySubnet :: Text
  -- ^ The session's subnet, which alone may use the proxy.
  , proxyHosts :: [Text]
  -- ^ The hosts it allows, one a line.
  , proxyImage :: Text
  -- ^ The proxy image, by its id.
  }
  deriving stock (Eq, Show)

-- | The proxy container of one session, on its internal network, started
-- before the first run and stopped after the last, whether or not a run
-- throws. The callback gets the proxy's URL.
withProxy :: ProxyConfig -> (Text -> IO a) -> IO a
withProxy config run = bracket start stop run
  where
    start = do
      createDirectoryIfMissing True confDir
      writeSquidConf config
      TIO.writeFile (confDir </> "approved-hosts.txt") (T.unlines (filter validHost (proxyHosts config)))
      makeCertificate confDir
      startProxy config
      pure proxyUrl
    stop _ = stopProxy (proxyName config)
    confDir = proxyDir config </> "proxy-conf"
    proxyUrl = "http://" <> proxyAddress config <> ":3128"

-- | Make the throwaway certificate squid shows only to a client whose
-- tunnel it refused. It is never trusted; it only lets squid start with the
-- TLS-name check. A host without openssl leaves the proxy to fail, which
-- the run's result then says.
makeCertificate :: FilePath -> IO ()
makeCertificate confDir = do
  _ <- try (readCreateProcessWithExitCode (proc "openssl" arguments) "") :: IO (Either SomeException (ExitCode, String, String))
  mapM_ readable [confDir </> "proxy.key", confDir </> "proxy.pem"]
  where
    arguments =
      [ "req", "-x509", "-newkey", "ec", "-pkeyopt", "ec_paramgen_curve:P-256"
      , "-nodes", "-days", "1", "-subj", "/CN=dfreview-proxy"
      , "-keyout", confDir </> "proxy.key"
      , "-out", confDir </> "proxy.pem"
      ]
    readable path = do
      present <- doesFileExist path
      when present (setFileMode path 0o444)

-- | The @squid.conf@ of one session, from the repository's template.
writeSquidConf :: ProxyConfig -> IO ()
writeSquidConf config = do
  root <- maybe "." id <$> lookupEnv "DFREVIEW_ROOT"
  let confDir = proxyDir config </> "proxy-conf"
      templatePath = root </> "sandbox" </> "egress" </> "squid.conf"
  present <- doesFileExist templatePath
  template <- if present then TIO.readFile templatePath else pure defaultTemplate
  dns <- maybe "1.1.1.1 8.8.8.8" T.pack <$> lookupEnv "DFREVIEW_PROXY_DNS"
  TIO.writeFile
    (confDir </> "squid.conf")
    (squidConf template (proxyAddress config) (proxySubnet config) dns)

-- The session's own template, when the repository's is not there: the same
-- rules, without the TLS name check the run image's proxy does.
defaultTemplate :: Text
defaultTemplate =
  "http_port {{PROXY_IP}}:3128\n\
  \acl run_net src {{RUN_NET}}\n\
  \acl CONNECT method CONNECT\n\
  \acl tls_port port 443\n\
  \acl approved dstdomain \"/etc/dfreview/squid/approved-hosts.txt\"\n\
  \http_access deny !run_net\n\
  \http_access deny !CONNECT\n\
  \http_access deny !tls_port\n\
  \http_access deny !approved\n\
  \http_access allow run_net\n\
  \http_access deny all\n"

-- | Start the proxy container on the session's network: read-only, without
-- capabilities, as @nobody@, with a small share of the session's resources.
startProxy :: ProxyConfig -> IO ()
startProxy config = do
  let confDir = proxyDir config </> "proxy-conf"
      args =
        concat
          [ ["run", "-d", "--name", T.unpack (proxyName config)]
          , ["--network", T.unpack (proxyNetwork config), "--ip", T.unpack (proxyAddress config)]
          , ["--read-only", "--tmpfs", "/tmp:rw,nosuid,nodev,size=64m"]
          , ["--tmpfs", "/var/log/squid:rw,nosuid,nodev,size=256m"]
          , ["--tmpfs", "/var/cache/squid:rw,nosuid,nodev,size=64m"]
          , ["--cap-drop", "ALL", "--security-opt", "no-new-privileges", "--user", "65534:65534"]
          , ["--cpus", "1", "--memory", "512m", "--memory-swap", "512m", "--pids-limit", "256"]
          , ["-v", confDir <> ":/etc/dfreview/squid:ro"]
          , [T.unpack (proxyImage config)]
          ]
  _ <- runDocker args 30 "/dev/null"
  pure ()

-- | Stop the proxy container, by name, and remove it.
stopProxy :: Text -> IO ()
stopProxy name = do
  _ <- runDocker ["rm", "-f", T.unpack name] 30 "/dev/null"
  pure ()
