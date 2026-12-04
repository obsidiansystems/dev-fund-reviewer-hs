-- | The LocalNet a run may need: which Splice version the delivered commit
-- asks for, and the compose invocation that starts it, one per session at
-- most.
module Dfreview.Sandbox.Localnet
  ( Versions (..)
  , loadVersions
  , pickVersion
  , composeArgs
  , LocalnetConfig (..)
  , withLocalnet
  ) where

import Control.Exception (finally)
import Data.Aeson (eitherDecodeStrict')
import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Dfreview.Regex (captures, matches, regex)
import Dfreview.Sandbox.Docker (networkCreateArgs, networkRemoveArgs, runDocker, runDockerWithEnv)
import Dfreview.Sandbox.Project (ProjectFiles, filesOf)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist)
import System.FilePath (takeDirectory, (</>))

-- | The versions of @sandbox/localnet/versions.json@: the MainNet version,
-- the Canton version of each Splice release, and the bundles that are on
-- the host.
data Versions = Versions
  { versionsMainnet :: Text
  , versionsCanton :: Map Text Text
  -- ^ By Canton version: the Splice release that runs it.
  , versionsPinned :: [Text]
  -- ^ The Splice versions whose compose tree is in @sandbox/localnet/@.
  }
  deriving stock (Eq, Show)

-- The `canton` member of versions.json, whose `versions` maps Canton
-- versions to the Splice releases that run them.
rawCantonVersions :: Map Text (Map Text (Map Text Text)) -> Map Text Text
rawCantonVersions raw = fromMaybe Map.empty (Map.lookup "versions" =<< Map.lookup "canton" raw)

-- | The versions, from the repository's @sandbox/localnet/@ folder.
loadVersions :: FilePath -> IO Versions
loadVersions root = do
  let path = root </> "sandbox" </> "localnet" </> "versions.json"
  bytes <- BS.readFile path
  raw <- case eitherDecodeStrict' bytes of
    Right value -> pure value
    Left err -> fail (path <> ": " <> err)
  let mainnet = fromMaybe "" (mainnetOf raw)
      canton = rawCantonVersions raw
      pinned = Map.keys (fromMaybe Map.empty (Map.lookup "pinned" raw))
  pure Versions {versionsMainnet = mainnet, versionsCanton = canton, versionsPinned = pinned}
  where
    mainnetOf :: Map Text (Map Text (Map Text Text)) -> Maybe Text
    mainnetOf rawOuter = Map.lookup "splice" (fromMaybe Map.empty (Map.lookup "mainnet" (fromMaybe Map.empty (Map.lookup "mainnet" rawOuter))))

-- | The Splice version a repository's own files pin, else the MainNet
-- version when a README names the LocalNet endpoints a test would use.
-- 'Nothing' when the delivery says nothing about a LocalNet.
pickVersion :: ProjectFiles -> Versions -> Maybe Text
pickVersion files versions
  | not (null pins) = preferPinned pins
  | any namesLocalnet readmeTexts = mainnet
  | otherwise = Nothing
  where
    pins = concatMap (splicePins . snd) (fileTexts versionFilePaths)
    readmeTexts = mapMaybe (`filesOf` files) readmePaths
    mainnet =
      if T.null (versionsMainnet versions)
        then Nothing
        else Just (versionsMainnet versions)
    preferPinned found = case filter (`elem` versionsPinned versions) found of
      (first_ : _) -> Just first_
      [] -> case found of
        (first_ : _) -> Just first_
        [] -> Nothing
    fileTexts paths = mapMaybe (\p -> (,) p <$> filesOf p files) paths

-- The files that may pin a Splice version, in the order they are read.
versionFilePaths :: [FilePath]
versionFilePaths =
  [ ".env"
  , "quickstart/.env"
  , "Makefile"
  , "compose.yaml"
  , "docker-compose.yml"
  , "docker-compose.yaml"
  , "scripts/src/lib/version-config.json"
  ]

-- The files whose text may name the LocalNet endpoints a test uses.
readmePaths :: [FilePath]
readmePaths = ["README.md", "README.rst", "README.adoc", "readme.md", "Readme.md"]

-- | The Splice versions one file pins, as the LocalNet tooling does.
splicePins :: Text -> [Text]
splicePins text =
  mapMaybe (`pinOf` text) pinPatterns
  where
    pinOf pattern_ source = case captures pattern_ source of
      Just (version : _) -> Just version
      _ -> Nothing
    pinPatterns =
      [ regex "\\bSPLICE_VERSION\\s*(?::=|\\?=|=|:)\\s*[\"']?v?(\\d+\\.\\d+\\.\\d+)"
      , regex "\\bspliceVersion[\"']?\\s*[:=]\\s*[\"']v?(\\d+\\.\\d+\\.\\d+)[\"']"
      , regex "\\b(\\d+\\.\\d+\\.\\d+)_splice-node\\.tar\\.gz\\b"
      ]

-- | The arguments of @docker compose@ for one LocalNet: its project name,
-- the tree of the pinned version, and the override that keeps its network
-- internal and its containers in the session.
composeArgs :: Text -> FilePath -> [String]
composeArgs project tree =
  concat
    [ ["compose", "-p", T.unpack project, "--project-directory", tree]
    , ["-f", tree </> "compose.yaml"]
    , ["-f", tree </> "resource-constraints.yaml"]
    , ["-f", takeDirectory tree </> "dfr-ln-override.yaml"]
    , ["-f", tree </> "images.yaml"]
    , ["up", "-d", "--wait", "--wait-timeout", "300", "--pull", "never", "--no-build"]
    ]

-- | Where one session's LocalNet runs and how it is labelled.
data LocalnetConfig = LocalnetConfig
  { localnetRoot :: FilePath
  -- ^ The repository whose @sandbox/localnet/@ holds the compose trees.
  , localnetVersion :: Text
  -- ^ The Splice version to start.
  , localnetNetwork :: Text
  -- ^ The network the runner makes for it.
  , localnetSubnet :: Text
  -- ^ That network's subnet.
  , localnetProject :: Text
  -- ^ Its compose project name.
  , localnetSession :: Text
  -- ^ The session id its containers carry.
  , localnetDeadline :: UTCTime
  -- ^ The session's deadline, as its containers carry it.
  , localnetDataDir :: FilePath
  -- ^ Postgres's data folder on the session's disk.
  , localnetLog :: FilePath
  -- ^ Where docker compose's own output is kept.
  }
  deriving stock (Eq, Show)

-- | The LocalNet of one session, at most one: started with the compose
-- tree of the pinned version, on its own internal network, and taken down
-- with its volumes after the last run. 'Nothing' when the version has no
-- tree on the host or compose would not start it, which the run's result
-- says.
withLocalnet :: LocalnetConfig -> IO a -> IO (Maybe a)
withLocalnet config run = do
  let tree = localnetRoot config </> "sandbox" </> "localnet" </> T.unpack (localnetVersion config)
  present <- doesDirectoryExist tree
  if not present
    then pure Nothing
    else do
      createDirectoryIfMissing True (localnetDataDir config)
      (made, _) <- runDocker (networkCreateArgs (localnetNetwork config) (localnetSubnet config)) 60 "/dev/null"
      if made /= Just 0
        then pure Nothing
        else do
          (started, _) <- runDockerWithEnv (composeEnv config) (composeArgs (localnetProject config) tree) 360 (localnetLog config)
          if started /= Just 0
            then close config >> pure Nothing
            else Just <$> (run `finally` close config)

-- | The variables the compose override reads.
composeEnv :: LocalnetConfig -> [(Text, Text)]
composeEnv config =
  [ ("DOCKER_NETWORK", localnetNetwork config)
  , ("DFR_SESSION", localnetSession config)
  , ("DFR_DEADLINE", T.pack (show (floor (utcTimeToPOSIXSeconds (localnetDeadline config)) :: Integer)))
  , ("DFR_CGROUP_PARENT", "dfreview.slice")
  , ("DFR_LN_PG_DATA", T.pack (localnetDataDir config))
  ]

-- | Take the LocalNet down, with its volumes, and remove its network.
close :: LocalnetConfig -> IO ()
close config = do
  _ <- runDocker ["compose", "-p", T.unpack (localnetProject config), "down", "-v"] 120 "/dev/null"
  _ <- runDocker (networkRemoveArgs (localnetNetwork config)) 30 "/dev/null"
  pure ()

-- | Whether a README names the LocalNet ports, hosts or variables a test
-- would use.
namesLocalnet :: Text -> Bool
namesLocalnet text =
  matches (regex "\\b(?:localhost|127\\.0\\.0\\.1):(?:2901|2902|2903|2961|2975|3901|5012|5014)\\b") text
    || matches (regex "\\b(?:wallet|scan|sv|ans|json-ledger-api|grpc-ledger-api)\\.localhost\\b") text
    || matches (regex "\\b(?:CANTON_TEST_ENDPOINT|CANTON_JSON_LEDGER_API_URL|LOCALNET_[A-Z0-9_]+)\\b") text
