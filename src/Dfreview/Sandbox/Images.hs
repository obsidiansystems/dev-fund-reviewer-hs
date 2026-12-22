-- | The two container images of the test environment: how
-- @sandbox\/images.json@ pins them, and the ids this Docker gives them.
--
-- The pinned id is the SHA-256 of an image's configuration, the id that
-- Docker's classic image store gives the image. Docker's containerd image
-- store names an image by its manifest instead. So an image is found by its
-- pinned id, or else under its pinned tag when it has the pinned identity
-- ('imageIdentity'), which both stores give alike. Containers start from
-- the id this Docker gives the image it found.
module Dfreview.Sandbox.Images
  ( Pin (..)
  , Pinned (..)
  , Images (..)
  , loadImages
  , pinProblem
  , imageId
  , imageIdentity
  , taggedId
  , findImage
  , findImages
  ) where

import Control.Exception (IOException, try)
import Control.Monad (guard)
import Data.Aeson (FromJSON (..), Value (..), decodeStrict', encode, genericParseJSON, toJSON, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Base64.Types (extractBase64)
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Lazy qualified as BL
import Data.Char (isHexDigit)
import Data.Foldable (toList)
import Data.List (sort, sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Config (Root (..), rootFile)
import Dfreview.Json (readJsonFile, recordOptions, sha256Hex)
import Dfreview.Process (cmd, output)
import GHC.Generics (Generic)

-- | One image as @sandbox\/images.json@ pins it.
data Pin = Pin
  { pinId :: Text
  -- ^ The SHA-256 of the image's configuration.
  , pinTag :: Text
  -- ^ The name the image is loaded under.
  , pinIdentity :: Text
  -- ^ The image's 'imageIdentity'.
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON Pin where parseJSON = genericParseJSON (recordOptions "pin")

-- | The images of the test environment, as @sandbox\/images.json@ pins
-- them.
data Pinned = Pinned
  { pinnedRun :: Pin
  -- ^ The image that builds and tests the delivered code.
  , pinnedProxy :: Pin
  -- ^ The image of the proxy that reaches the approved package sources.
  , pinnedDamlSdks :: [Text]
  -- ^ The versions of the Daml SDK that are built into the run image.
  }
  deriving stock (Eq, Show)

instance FromJSON Pinned where
  parseJSON = withObject "test environment images" $ \o -> do
    run <- o .: "run"
    proxy <- o .: "proxy"
    sdks <- withObject "run image" (\image -> image .:? "daml" .!= []) run
    runPin <- parseJSON run
    proxyPin <- parseJSON proxy
    pure Pinned{pinnedRun = runPin, pinnedProxy = proxyPin, pinnedDamlSdks = sdks}

-- | The ids this Docker gives the pinned images, which a session's
-- containers start from.
data Images = Images
  { imagesRun :: Text
  -- ^ The image that builds and tests the delivered code.
  , imagesProxy :: Text
  -- ^ The image of the proxy.
  }
  deriving stock (Eq, Show)

-- | The images @sandbox\/images.json@ pins, when the file can be read and
-- each id and identity looks like one.
loadImages :: Root -> IO (Either Text Pinned)
loadImages root = do
  loaded <- try (readJsonFile path)
  pure $ case loaded of
    Left (problem :: IOException) -> Left (T.pack path <> ": " <> T.pack (show problem))
    Right (Left problem) -> Left problem
    Right (Right pinned)
      | Just problem <- pinProblem "run" (pinnedRun pinned) -> Left problem
      | Just problem <- pinProblem "proxy" (pinnedProxy pinned) -> Left problem
      | otherwise -> Right pinned
  where
    path = rootFile root "sandbox/images.json"

-- | What is wrong with one image's pin, if anything. Its tag is given to
-- docker as an argument, so one that starts like an option is refused.
pinProblem :: Text -> Pin -> Maybe Text
pinProblem name pin
  | not (imageId (pinId pin)) = problem "id is not sha256:<64 hex>" (pinId pin)
  | not (imageId (pinIdentity pin)) = problem "identity is not sha256:<64 hex>" (pinIdentity pin)
  | "-" `T.isPrefixOf` pinTag pin = problem "tag starts like an option" (pinTag pin)
  | otherwise = Nothing
  where
    -- what is wrong with one field of the image's pin, and the field's value
    problem what value = Just ("sandbox/images.json: the " <> name <> " image " <> what <> ": " <> value)

-- | Whether the text is @sha256:@ and 64 hexadecimal characters.
imageId :: Text -> Bool
imageId text = case T.stripPrefix "sha256:" text of
  Just digest -> T.length digest == 64 && T.all isHexDigit digest
  Nothing -> False

-- | The identity of an image that neither of Docker's image stores
-- changes, from what @docker image inspect@ prints of it: the SHA-256 of
-- its layers, in order, and of each field of its configuration that decides
-- what a container of it runs. A field one store leaves out and the other
-- prints empty counts as empty on both. Each text is written in base64
-- before the list is hashed, as the identities in @sandbox\/images.json@
-- were computed. 'Nothing' for an answer that is not one image.
imageIdentity :: Value -> Maybe Text
imageIdentity answer = identityOf =<< oneImage answer

-- | The 'imageIdentity' of one image.
identityOf :: KeyMap Value -> Maybe Text
identityOf image = do
  config <- asObject (at "Config" image)
  fields <-
    sequence
      [ named "architecture" (asText (at "Architecture" image))
      , named "os" (asText (at "Os" image))
      , named "variant" (asText (at "Variant" image))
      , named "layers" (asTexts . at "Layers" =<< asObject (at "RootFS" image))
      , named "entrypoint" (asTexts (at "Entrypoint" config))
      , named "cmd" (asTexts (at "Cmd" config))
      , named "env" (asTexts (at "Env" config))
      , named "user" (asText (at "User" config))
      , named "workingDir" (asText (at "WorkingDir" config))
      , named "volumes" (asNames (at "Volumes" config))
      , named "exposedPorts" (asNames (at "ExposedPorts" config))
      , named "labels" (asPairs (at "Labels" config))
      , named "stopSignal" (asText (at "StopSignal" config))
      , named "shell" (asTexts (at "Shell" config))
      , named "healthcheck" (asTexts . at "Test" =<< asObject (at "Healthcheck" config))
      ]
  pure ("sha256:" <> sha256Hex (BL.toStrict (encode fields)))
  where
    named name = fmap (\value -> [String name, value])
    at key object = fromMaybe Null (KeyMap.lookup key object)

-- | The one image of an answer of @docker image inspect@.
oneImage :: Value -> Maybe (KeyMap Value)
oneImage = \case
  Array items | [Object image] <- toList items -> Just image
  _ -> Nothing

-- | A text in base64. A field that is not there is an empty text.
asText :: Value -> Maybe Value
asText = \case
  Null -> Just (String "")
  String value -> Just (String (base64 value))
  _ -> Nothing

-- | A list of texts, each in base64. A list that is not there is empty.
asTexts :: Value -> Maybe Value
asTexts = \case
  Null -> Just (Array mempty)
  Array items -> Array <$> traverse asText items
  _ -> Nothing

-- | An object. One that is not there is empty.
asObject :: Value -> Maybe (KeyMap Value)
asObject = \case
  Null -> Just KeyMap.empty
  Object object -> Just object
  _ -> Nothing

-- | The names of an object's fields, each in base64, in order.
asNames :: Value -> Maybe Value
asNames value = toJSON . sort . map (base64 . Key.toText) . KeyMap.keys <$> asObject value

-- | The fields of an object as pairs of texts in base64, in the order of
-- their names.
asPairs :: Value -> Maybe Value
asPairs value = do
  encoded <- traverse asText =<< asObject value
  let keyed = sortOn fst [(base64 (Key.toText key), entry) | (key, entry) <- KeyMap.toList encoded]
  pure (toJSON [[String key, entry] | (key, entry) <- keyed])

-- | A text's UTF-8 bytes in base64.
base64 :: Text -> Text
base64 = extractBase64 . Base64.encodeBase64 . TE.encodeUtf8

-- | The id Docker gives the one image of an answer of @docker image
-- inspect@, when that image has the pinned identity.
taggedId :: Pin -> Value -> Maybe Text
taggedId pin answer = do
  image <- oneImage answer
  String found <- KeyMap.lookup "Id" image
  guard (imageId found && identityOf image == Just (pinIdentity pin))
  pure found

-- | The id this Docker gives a pinned image, or 'Nothing' when it does not
-- have it: the classic image store knows the image by its pinned id, and
-- either store has it under its pinned tag with its pinned identity. The
-- tag is looked up only when no image has the id.
findImage :: Pin -> IO (Maybe Text)
findImage pin = do
  byId <- output (cmd "docker" ["image", "inspect", "--format", "{{.Id}}", T.unpack (pinId pin)])
  if byId == Just (pinId pin)
    then pure byId
    else do
      byTag <- output (cmd "docker" ["image", "inspect", T.unpack (pinTag pin)])
      pure (byTag >>= decodeStrict' . TE.encodeUtf8 >>= taggedId pin)

-- | The ids this Docker gives the two pinned images, or the first of them
-- it does not have. The proxy image is looked up only when the run image
-- is there.
findImages :: Pinned -> IO (Either Text Images)
findImages pinned = do
  run <- findImage (pinnedRun pinned)
  case run of
    Nothing -> pure (Left (notLoaded (pinnedRun pinned)))
    Just runFound -> do
      proxy <- findImage (pinnedProxy pinned)
      pure $ case proxy of
        Nothing -> Left (notLoaded (pinnedProxy pinned))
        Just proxyFound -> Right Images{imagesRun = runFound, imagesProxy = proxyFound}
  where
    notLoaded pin = "the image " <> pinId pin <> " that sandbox/images.json names is not loaded on this host"
