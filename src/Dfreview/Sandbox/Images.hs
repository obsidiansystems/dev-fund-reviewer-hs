-- | The two container images of the test environment, as
-- @sandbox\/images.json@ records them. Containers are started by image id,
-- the SHA-256 of the image's configuration, so a run uses exactly the
-- images this commit of the bot names.
module Dfreview.Sandbox.Images
  ( Images (..)
  , loadImages
  , imageId
  ) where

import Control.Exception (IOException, try)
import Data.Aeson (FromJSON (..), withObject, (.!=), (.:), (.:?))
import Data.Char (isHexDigit)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (Root (..), rootFile)
import Dfreview.Json (readJsonFile)

-- | The images of the test environment.
data Images = Images
  { imagesRun :: Text
  -- ^ The id of the image that builds and tests the delivered code.
  , imagesProxy :: Text
  -- ^ The id of the image of the proxy that reaches the approved package
  -- sources.
  , imagesDamlSdks :: [Text]
  -- ^ The versions of the Daml SDK that are built into the run image.
  }
  deriving stock (Eq, Show)

instance FromJSON Images where
  parseJSON = withObject "test environment images" $ \o -> do
    run <- o .: "run"
    proxy <- o .: "proxy"
    runId <- withObject "run image" (.: "id") run
    sdks <- withObject "run image" (\image -> image .:? "daml" .!= []) run
    proxyId <- withObject "proxy image" (.: "id") proxy
    pure Images {imagesRun = runId, imagesProxy = proxyId, imagesDamlSdks = sdks}

-- | The images @sandbox\/images.json@ names, when the file can be read and
-- both ids look like an image id.
loadImages :: Root -> IO (Either Text Images)
loadImages root = do
  loaded <- try (readJsonFile path)
  pure $ case loaded of
    Left (problem :: IOException) -> Left (T.pack path <> ": " <> T.pack (show problem))
    Right (Left problem) -> Left problem
    Right (Right images)
      | not (imageId (imagesRun images)) ->
          Left ("sandbox/images.json: the run image id is not sha256:<64 hex>: " <> imagesRun images)
      | not (imageId (imagesProxy images)) ->
          Left ("sandbox/images.json: the proxy image id is not sha256:<64 hex>: " <> imagesProxy images)
      | otherwise -> Right images
  where
    path = rootFile root "sandbox/images.json"

-- | Whether the text is @sha256:@ and 64 hexadecimal characters.
imageId :: Text -> Bool
imageId text = case T.stripPrefix "sha256:" text of
  Just digest -> T.length digest == 64 && T.all isHexDigit digest
  Nothing -> False
