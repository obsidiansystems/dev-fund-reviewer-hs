-- | The LocalNet a run may need: which Splice version the delivered commit
-- asks for, and the @docker compose@ invocation that starts it. A session
-- starts at most one.
module Dfreview.Sandbox.Localnet
  ( Versions (..)
  , Bundle (..)
  , loadVersions
  , pickVersion
  , LocalnetConfig (..)
  , composeArgs
  , composeEnv
  , composeProblem
  , withLocalnet
  ) where

import Control.Exception (finally)
import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Dfreview.Json (readJsonFile)
import Dfreview.Regex (captures, matches, regex)
import Dfreview.Sandbox.Docker (Commands, InternalNetwork (..), networkCreateArgs, networkRemoveArgs, runDocker, runDockerWithEnv)
import Dfreview.Sandbox.Localnet.Tree (imagesFile, pinsDir, treeDir, treeProblem)
import Dfreview.Sandbox.Names (Labels (..), sliceName)
import Dfreview.Sandbox.Output (failLine)
import Dfreview.Sandbox.Project (ProjectFiles, filesOf)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))

-- | What @sandbox\/localnet\/versions.json@ says: the Splice version MainNet
-- runs, and the release bundle of every version the bot pins.
data Versions = Versions
  { versionsMainnet :: Text
  , versionsPinned :: Map Text Bundle
  -- ^ By Splice version.
  }
  deriving stock (Eq, Show)

-- | A release bundle: where to download it and the SHA-256 it must have.
data Bundle = Bundle
  { bundleUrl :: Text
  , bundleSha256 :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON Versions where
  parseJSON = withObject "LocalNet versions" $ \o -> do
    mainnet <- o .: "mainnet" >>= withObject "mainnet" (.: "splice")
    pinned <- o .: "pinned"
    pure Versions{versionsMainnet = mainnet, versionsPinned = pinned}

instance FromJSON Bundle where
  parseJSON = withObject "pinned version" $ \o ->
    o .: "bundle"
      >>= withObject
        "bundle"
        ( \b -> do
            url <- b .: "url"
            sha <- b .: "sha256"
            pure Bundle{bundleUrl = url, bundleSha256 = sha}
        )

-- | The versions, from the @sandbox\/localnet\/@ folder of the bot's
-- repository.
loadVersions :: FilePath -> IO Versions
loadVersions root = do
  loaded <- readJsonFile (pinsDir root </> "versions.json")
  either (fail . T.unpack) pure loaded

-- | The Splice version a LocalNet for this repository should run.
--
-- It is the version the repository's own files pin, preferring one the bot
-- has pinned too. When the files pin none but a README names LocalNet's
-- ports, hosts or variables, it is the version MainNet runs. 'Nothing'
-- means the delivery says nothing about a LocalNet.
pickVersion :: ProjectFiles -> Versions -> Maybe Text
pickVersion files versions = case pins of
  [] | any namesLocalnet readmeTexts -> mainnet
  [] -> Nothing
  first : _ -> case filter (`Map.member` versionsPinned versions) pins of
    known : _ -> Just known
    [] -> Just first
  where
    pins = concatMap splicePins (mapMaybe (`filesOf` files) versionFilePaths)
    readmeTexts = mapMaybe (`filesOf` files) readmePaths
    mainnet =
      if T.null (versionsMainnet versions)
        then Nothing
        else Just (versionsMainnet versions)

-- | The files that may pin a Splice version, in the order they are read.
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

-- | The files whose text may name the LocalNet endpoints a test uses.
readmePaths :: [FilePath]
readmePaths = ["README.md", "README.rst", "README.adoc", "readme.md", "Readme.md"]

-- | The Splice versions one file pins, in the forms the LocalNet tooling
-- itself uses.
splicePins :: Text -> [Text]
splicePins text = mapMaybe pinOf pinPatterns
  where
    pinOf pattern_ = case captures pattern_ text of
      Just (version : _) -> Just version
      _ -> Nothing
    pinPatterns =
      [ regex "\\bSPLICE_VERSION\\s*(?::=|\\?=|=|:)\\s*[\"']?v?(\\d+\\.\\d+\\.\\d+)"
      , regex "\\bspliceVersion[\"']?\\s*[:=]\\s*[\"']v?(\\d+\\.\\d+\\.\\d+)[\"']"
      , regex "\\b(\\d+\\.\\d+\\.\\d+)_splice-node\\.tar\\.gz\\b"
      ]

-- | Whether a README names the LocalNet ports, hosts or variables a test
-- would use.
namesLocalnet :: Text -> Bool
namesLocalnet text =
  matches (regex "\\b(?:localhost|127\\.0\\.0\\.1):(?:2901|2902|2903|2961|2975|3901|5012|5014)\\b") text
    || matches (regex "\\b(?:wallet|scan|sv|ans|json-ledger-api|grpc-ledger-api)\\.localhost\\b") text
    || matches (regex "\\b(?:CANTON_TEST_ENDPOINT|CANTON_JSON_LEDGER_API_URL|LOCALNET_[A-Z0-9_]+)\\b") text

-- | Where one session's LocalNet runs and how it is labelled.
data LocalnetConfig = LocalnetConfig
  { localnetRepository :: FilePath
  -- ^ The bot's repository, whose @sandbox\/localnet\/@ holds the pins.
  , localnetBundles :: FilePath
  -- ^ The host's folder of pulled versions.
  , localnetVersion :: Text
  -- ^ The Splice version to start.
  , localnetNetwork :: InternalNetwork
  -- ^ The LocalNet's own network. Its name is also the compose project.
  , localnetLabels :: Labels
  -- ^ The session its containers and volumes belong to.
  , localnetDataDir :: FilePath
  -- ^ The folder for Postgres's data, on the session's disk.
  , localnetLog :: FilePath
  -- ^ Where the output of @docker compose@ is kept.
  }
  deriving stock (Eq, Show)

-- | The arguments of @docker compose up@ for one LocalNet: the release's
-- own compose files, then the bot's override, which removes every
-- published port and puts the containers on the session's network, then
-- the images by digest. Compose may neither pull nor build an image.
composeArgs :: LocalnetConfig -> Bool -> [String]
composeArgs config hasConstraints =
  concat
    [ ["compose", "-p", T.unpack (internalName (localnetNetwork config)), "--project-directory", tree]
    , ["--env-file", tree </> "compose.env", "--env-file", tree </> "env" </> "common.env"]
    , ["-f", tree </> "compose.yaml"]
    , concat [["-f", tree </> "resource-constraints.yaml"] | hasConstraints]
    , ["-f", pins </> "dfr-ln-override.yaml"]
    , ["-f", imagesFile pins (localnetVersion config)]
    , ["--profile", "sv", "--profile", "app-provider", "--profile", "app-user"]
    , ["up", "-d", "--wait", "--wait-timeout", "300", "--pull", "never", "--no-build"]
    ]
  where
    tree = treeDir (localnetBundles config) (localnetVersion config)
    pins = pinsDir (localnetRepository config)

-- | The variables the release's compose files and the bot's override read.
composeEnv :: LocalnetConfig -> [(Text, Text)]
composeEnv config =
  [ ("LOCALNET_DIR", T.pack (treeDir (localnetBundles config) (localnetVersion config)))
  , ("IMAGE_TAG", localnetVersion config)
  , ("PARTY_HINT", "localnet-localparty-1")
  , ("DOCKER_NETWORK", internalName (localnetNetwork config))
  , ("DFR_SESSION", labelsSession labels)
  , ("DFR_DEADLINE", T.pack (show (floor (utcTimeToPOSIXSeconds (labelsDeadline labels)) :: Integer)))
  , ("DFR_CGROUP_PARENT", sliceName)
  , ("DFR_LN_PG_DATA", T.pack (localnetDataDir config))
  ]
  where
    labels = localnetLabels config

-- | Why @docker compose up@ did not bring a LocalNet up: that the time
-- limit ended it, or else compose's own error, the line of its output
-- most worth quoting.
composeProblem :: Bool -> Text -> Text
composeProblem timedOut printed
  | timedOut = "docker compose did not bring it up in time"
  | otherwise = "docker compose did not bring it up: " <> failLine printed

-- | Run an action while the session's LocalNet is up, and take the
-- LocalNet down afterwards, with its volumes and its network. 'Left' says
-- why the LocalNet did not start; the action is then not run.
--
-- The compose tree on the host is checked against the pinned checksum list
-- first, so a LocalNet never starts from files the bot's repository does
-- not vouch for.
withLocalnet :: Commands -> LocalnetConfig -> IO a -> IO (Either Text a)
withLocalnet commands config action = do
  problem <- treeProblem (pinsDir (localnetRepository config)) (localnetBundles config) (localnetVersion config)
  case problem of
    Just why -> pure (Left why)
    Nothing -> do
      createDirectoryIfMissing True (localnetDataDir config)
      (made, _) <- runDocker commands (networkCreateArgs (localnetLabels config) (localnetNetwork config)) 60 "/dev/null"
      if made /= Just 0
        then pure (Left "its network could not be created")
        else do
          hasConstraints <- doesFileExist (treeDir (localnetBundles config) (localnetVersion config) </> "resource-constraints.yaml")
          (started, timedOut) <- runDockerWithEnv commands (composeEnv config) (composeArgs config hasConstraints) 360 (localnetLog config)
          if started /= Just 0
            then do
              close commands config
              present <- doesFileExist (localnetLog config)
              printed <- if present then TE.decodeUtf8Lenient <$> BS.readFile (localnetLog config) else pure ""
              pure (Left (composeProblem timedOut printed))
            else Right <$> (action `finally` close commands config)

-- | Take the LocalNet down, with its volumes, and remove its network.
close :: Commands -> LocalnetConfig -> IO ()
close commands config = do
  let project = T.unpack (internalName (localnetNetwork config))
  _ <- runDocker commands ["compose", "-p", project, "down", "-v"] 120 "/dev/null"
  _ <- runDocker commands (networkRemoveArgs (internalName (localnetNetwork config))) 30 "/dev/null"
  pure ()
