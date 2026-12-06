-- | Putting a Splice LocalNet version on the test host, and pinning a new
-- version.
--
-- A LocalNet is the release bundle's compose tree plus a set of container
-- images. 'pull' downloads the bundle, refuses it unless it has the pinned
-- SHA-256, extracts only the compose tree, checks the tree against the
-- pinned checksum list, and pulls each image by its pinned digest.
--
-- 'pin' is run once for a new version, by a maintainer. It writes the
-- checksum list of the tree and resolves each image tag to a digest, for
-- review in a pull request. After that, a tag is never trusted again.
module Dfreview.Host.Admin.LocalnetPull
  ( pull
  , pullPinned
  , pin
  , composeImages
  , repositoryOf
  , digestFor
  , imagesYaml
  ) where

import Control.Monad (forM, forM_, unless, void, when)
import Data.Aeson (Value (..), decodeStrict')
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (Day, getCurrentTime, utctDay)
import Dfreview.Config (Root (..))
import Dfreview.Host.Admin.Download (download, fileSha256)
import Dfreview.Process (cmd, inherit, must, output, run)
import Dfreview.Sandbox.Localnet (Bundle (..), Versions (..), loadVersions)
import Dfreview.Sandbox.Localnet.Tree
import Dfreview.Sandbox.Names (localnetRoot)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, removePathForcibly, renameFile)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))

-- | Pull one pinned version and check it.
pull :: Root -> Text -> IO ()
pull (Root root) version = do
  versions <- loadVersions root
  bundles <- localnetRoot
  let pins = pinsDir root
  pinned <- and <$> mapM doesFileExist [imagesFile pins version, sumsFile pins version]
  unless pinned $
    fail ("LocalNet " <> T.unpack version <> " has no images.yaml or localnet.sha256sums; pin it first with `dfreview-host localnet pin`")
  fetchTree versions bundles version
  problem <- treeProblem pins bundles version
  forM_ problem (fail . T.unpack)
  putStrLn "the compose tree matches the pinned checksum list"
  references <- imageRefs <$> TIO.readFile (imagesFile pins version)
  forM_ references $ \reference ->
    unless (pinnedByDigest reference) (fail ("not pinned by digest: " <> T.unpack reference))
  forM_ references $ \reference -> inherit (cmd "docker" ["pull", "-q", T.unpack reference])
  putStrLn ("LocalNet " <> T.unpack version <> " is on this host")

-- | Pull every version the bot's files pin with images.
pullPinned :: Root -> IO ()
pullPinned (Root root) = do
  versions <- loadVersions root
  forM_ (Map.keys (versionsPinned versions)) $ \version -> do
    pinned <- doesFileExist (imagesFile (pinsDir root) version)
    if pinned
      then pull (Root root) version
      else putStrLn ("LocalNet " <> T.unpack version <> " has a bundle but no images.yaml; pin it with `dfreview-host localnet pin`")

-- | Pin a version whose bundle @versions.json@ already names: write its
-- two pin files into a checkout of the bot's repository.
pin :: FilePath -> Text -> IO ()
pin checkout version = do
  versions <- loadVersions checkout
  bundles <- localnetRoot
  let pins = pinsDir checkout
      tree = treeDir bundles version
  fetchTree versions bundles version
  sums <- treeSums tree
  createDirectoryIfMissing True (takeDirectory (sumsFile pins version))
  TIO.writeFile (sumsFile pins version) sums
  putStrLn ("wrote " <> sumsFile pins version)
  services <- composeServices tree version
  resolved <- forM services $ \(service, image) -> do
    reference <- resolveDigest image
    pure (service, reference)
  today <- utctDay <$> getCurrentTime
  TIO.writeFile (imagesFile pins version) (imagesYaml version today resolved)
  putStrLn ("wrote " <> imagesFile pins version)

-- | Download the version's bundle unless the file on disk already has the
-- pinned SHA-256, and replace the version's compose tree with the one in
-- the bundle. A file with any other SHA-256 is deleted and never extracted.
--
-- The tree of a LocalNet that is running must not change under it, so
-- this refuses to run while any LocalNet container exists.
fetchTree :: Versions -> FilePath -> Text -> IO ()
fetchTree versions bundles version = do
  unless (validVersion version) (fail ("not a Splice version: " <> T.unpack version))
  bundle <- maybe (fail ("versions.json pins no bundle for " <> T.unpack version)) pure (Map.lookup version (versionsPinned versions))
  running <- output (cmd "docker" ["ps", "-q", "--filter", "label=dfreview.role=localnet"])
  unless (maybe True T.null running) (fail "LocalNet containers are running; their compose tree would change")
  let dir = versionDir bundles version
      archive = dir </> T.unpack version <> "_splice-node.tar.gz"
  createDirectoryIfMissing True dir
  present <- doesFileExist archive
  onDisk <- if present then Just <$> fileSha256 archive else pure Nothing
  if onDisk == Just (bundleSha256 bundle)
    then putStrLn "the bundle is on disk and its sha256 matches the pin"
    else do
      let partial = archive <> ".part"
      downloaded <- download (bundleUrl bundle) partial
      case downloaded of
        Left problem -> fail (T.unpack problem)
        Right (digest, bytes)
          | digest /= bundleSha256 bundle -> do
              removeFile partial
              fail ("the bundle's sha256 is " <> T.unpack digest <> ", not the pinned " <> T.unpack (bundleSha256 bundle) <> "; it was not extracted")
          | otherwise -> do
              renameFile partial archive
              putStrLn ("downloaded the bundle: " <> show bytes <> " bytes, sha256 " <> T.unpack digest)
  removePathForcibly (dir </> "splice-node")
  -- root must own the extracted files, not whoever the archive names
  void (must (cmd "tar" ["--no-same-owner", "-xzf", archive, "-C", dir, treeMember]))
  keep <- lookupEnv "KEEP_BUNDLE"
  unless (keep == Just "1") $ do
    removeFile archive
    putStrLn "deleted the bundle (KEEP_BUNDLE=1 keeps it)"

-- | The services of a release's compose tree and the image each names by
-- tag, as @docker compose config@ resolves them.
composeServices :: FilePath -> Text -> IO [(Text, Text)]
composeServices tree version = do
  hasConstraints <- doesFileExist (tree </> "resource-constraints.yaml")
  printed <-
    must . cmd "env" . concat $
      [ ["LOCALNET_DIR=" <> tree, "IMAGE_TAG=" <> T.unpack version, "PARTY_HINT=localnet-localparty-1"]
      , ["docker", "compose", "-p", "dfr-ln-pin", "--project-directory", tree]
      , ["--env-file", tree </> "compose.env", "--env-file", tree </> "env" </> "common.env"]
      , ["-f", tree </> "compose.yaml"]
      , concat [["-f", tree </> "resource-constraints.yaml"] | hasConstraints]
      , ["--profile", "sv", "--profile", "app-provider", "--profile", "app-user"]
      , ["config", "--format", "json"]
      ]
  maybe (fail "docker compose config did not print the services") pure (decodeStrict' (TE.encodeUtf8 printed) >>= composeImages)

-- | The service names and images of a compose configuration in JSON,
-- ordered by service.
composeImages :: Value -> Maybe [(Text, Text)]
composeImages = \case
  Object top
    | Just (Object services) <- KeyMap.lookup "services" top ->
        Just . sortOn fst $
          [ (Key.toText name, image)
          | (name, Object service) <- KeyMap.toList services
          , Just (String image) <- [KeyMap.lookup "image" service]
          ]
  _ -> Nothing

-- | Pull an image by its tag and return its reference with the digest the
-- tag resolved to, as @name:tag\@sha256:...@.
--
-- If the host already had another image under the same tag, the tag is
-- pointed back at that image, so pinning changes nothing for the host's
-- own containers.
resolveDigest :: Text -> IO Text
resolveDigest image = do
  let reference = T.takeWhile (/= '@') image
      idOf name = cmd "docker" ["image", "inspect", "--format", "{{.Id}}", T.unpack name]
  before <- output (idOf reference)
  inherit (cmd "docker" ["pull", "-q", T.unpack image])
  after <- must (idOf reference)
  when (maybe False (/= after) before) $ do
    void (run (cmd "docker" ["tag", T.unpack (fromMaybe "" before), T.unpack reference]))
    TIO.putStrLn (reference <> " pointed at another image on this host before the pull, and does again")
  digests <- must (cmd "docker" ["image", "inspect", "--format", "{{join .RepoDigests \"\\n\"}}", T.unpack after])
  digest <- maybe (fail ("docker lists no digest for " <> T.unpack image)) pure (digestFor (repositoryOf reference) digests)
  pure (reference <> "@" <> digest)

-- | An image reference without its tag.
repositoryOf :: Text -> Text
repositoryOf reference = case T.breakOnEnd ":" reference of
  (repository, tag)
    | not (T.null repository) && not (T.isInfixOf "/" tag) -> T.dropEnd 1 repository
  _ -> reference

-- | The digest of a repository among the lines of an image's
-- @RepoDigests@, each of which is @repository\@sha256:...@.
digestFor :: Text -> Text -> Maybe Text
digestFor repository digests =
  listToMaybe [digest | line <- T.lines digests, Just digest <- [T.stripPrefix (repository <> "@") (T.strip line)]]

-- | The text of a version's @images.yaml@: a compose fragment that sets
-- each service's image to a reference with a digest.
imagesYaml :: Text -> Day -> [(Text, Text)] -> Text
imagesYaml version day services =
  T.unlines $
    [ "# Splice LocalNet " <> version <> ". Every image is pinned by digest: `dfreview-host localnet pin`"
    , "# pulled each image by its tag on " <> T.pack (show day) <> " and recorded the digest that the tag"
    , "# resolved to. The tag stays in each reference for readability; Docker uses the digest."
    , "# `dfreview-host localnet pull` pulls these references, and a LocalNet is started with"
    , "# --pull never."
    , "services:"
    ]
      <> concat [["  " <> service <> ":", "    image: " <> reference] | (service, reference) <- services]
