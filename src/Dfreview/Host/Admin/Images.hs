-- | Building the two container images of the test environment and loading
-- them into the host's Docker.
--
-- The images are defined by the Nix flake in @sandbox\/nix\/@, whose lock
-- file pins every input, so the same commit of the bot builds the same
-- images. Each flake output is a program that writes the image to its
-- standard output; that output is piped into @docker image load@.
module Dfreview.Host.Admin.Images
  ( Built (..)
  , buildImages
  , loadedImage
  , parseInspect
  , withBuilt
  , withBuiltFrom
  , lockedNixpkgs
  ) where

import Control.Monad (forM)
import Data.Aeson (Value (..), decodeStrict', object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Dfreview.Config (Root, rootFile)
import Dfreview.Json (encodePretty, readJsonFile)
import Dfreview.Process (cmd, must, pipeInto)
import Dfreview.Sandbox.Images (imageIdentity)
import System.Directory (doesFileExist, makeAbsolute)
import System.FilePath ((</>))
import Text.Read (readMaybe)

-- | An image that was built and loaded.
data Built = Built
  { builtTag :: Text
  -- ^ The name Docker loaded it under.
  , builtId :: Text
  -- ^ The id Docker gave it: on the classic image store, the SHA-256 of
  -- its configuration.
  , builtIdentity :: Text
  -- ^ The identity it has on either of Docker's image stores.
  , builtBytes :: Integer
  }
  deriving stock (Eq, Show)

-- | The entries of @sandbox\/images.json@ and the flake outputs that build
-- them. The proxy image is small and is built first.
targets :: [(Text, Text)]
targets = [("proxy", "proxyImage"), ("run", "runImage")]

-- | Build and load both images and print their ids. With a file to write,
-- also record the ids there, in the form of @sandbox\/images.json@; that
-- file belongs in a checkout of the bot's repository, to be committed.
buildImages :: Root -> Maybe FilePath -> IO ()
buildImages root record = do
  flake <- makeAbsolute (rootFile root "sandbox/nix")
  built <- forM targets $ \(entry, target) -> do
    image <- buildImage flake target
    TIO.putStrLn (entry <> ": " <> builtTag image <> " " <> builtId image <> ", " <> T.pack (show (builtBytes image)) <> " bytes")
    pure (entry, image)
  case record of
    Nothing -> pure ()
    Just path -> do
      present <- doesFileExist path
      current <- if present then readJsonFile path >>= either (fail . T.unpack) pure else pure (object [])
      lock <- readJsonFile (flake </> "flake.lock") >>= either (fail . T.unpack) pure
      revision <- maybe (fail "flake.lock names no nixpkgs revision") pure (lockedNixpkgs lock)
      let updated = foldl (\value (entry, image) -> withBuilt entry image value) current built
      BS.writeFile path (encodePretty (withBuiltFrom revision updated))
      putStrLn ("wrote " <> path)

-- | Build one flake output and load the image it writes into Docker.
buildImage :: FilePath -> Text -> IO Built
buildImage flake target = do
  program <-
    must . cmd "nix" $
      [ "--extra-experimental-features"
      , "nix-command flakes"
      , "build"
      , "--no-link"
      , "--no-write-lock-file"
      , "--print-out-paths"
      , "path:" <> flake <> "#" <> T.unpack target
      ]
  loaded <- pipeInto (cmd (T.unpack program) []) (cmd "docker" ["image", "load"])
  tag <- maybe (fail ("docker did not say which image it loaded for " <> T.unpack target)) pure (loadedImage loaded)
  inspected <- must (cmd "docker" ["image", "inspect", "--format", "{{.Id}} {{.Size}}", T.unpack tag])
  (imageId, bytes) <- maybe (fail ("unexpected answer from docker image inspect: " <> T.unpack inspected)) pure (parseInspect inspected)
  answer <- must (cmd "docker" ["image", "inspect", T.unpack tag])
  identity <- maybe (fail ("docker image inspect did not print one image for " <> T.unpack tag)) pure (decodeStrict' (TE.encodeUtf8 answer) >>= imageIdentity)
  pure Built{builtTag = tag, builtId = imageId, builtIdentity = identity, builtBytes = bytes}

-- | The image named on the last @Loaded image:@ line that
-- @docker image load@ printed.
loadedImage :: Text -> Maybe Text
loadedImage = listToMaybe . reverse . mapMaybe (T.stripPrefix "Loaded image: " . T.strip) . T.lines

-- | An image's id and size, from the output of
-- @docker image inspect --format '{{.Id}} {{.Size}}'@.
parseInspect :: Text -> Maybe (Text, Integer)
parseInspect text = case T.words text of
  [imageId, size] -> (,) imageId <$> readMaybe (T.unpack size)
  _ -> Nothing

-- | The contents of @images.json@ with one entry's tag, id, identity and
-- size replaced. The entry's other fields, such as the Daml SDK versions of
-- the run image, are kept.
withBuilt :: Text -> Built -> Value -> Value
withBuilt entry image = \case
  Object top -> Object (KeyMap.insert key (Object (KeyMap.union fresh (existing top))) top)
  other -> other
  where
    key = Key.fromText entry
    existing top = case KeyMap.lookup key top of
      Just (Object fields) -> fields
      _ -> KeyMap.empty
    fresh =
      KeyMap.fromList
        [ ("tag", String (builtTag image))
        , ("id", String (builtId image))
        , ("identity", String (builtIdentity image))
        , ("bytes", Number (fromInteger (builtBytes image)))
        ]

-- | The contents of @images.json@ with the nixpkgs revision the images
-- were built from.
withBuiltFrom :: Text -> Value -> Value
withBuiltFrom revision = \case
  Object top -> Object (KeyMap.insert "builtWith" (object ["nixpkgs" .= revision]) top)
  other -> other

-- | The nixpkgs revision a @flake.lock@ pins.
lockedNixpkgs :: Value -> Maybe Text
lockedNixpkgs lock = case foldl step (Just lock) ["nodes", "nixpkgs", "locked", "rev"] of
  Just (String revision) -> Just revision
  _ -> Nothing
  where
    step value key = case value of
      Just (Object fields) -> KeyMap.lookup key fields
      _ -> Nothing
