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
import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Char (isHexDigit)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (Root (..), rootFile)
import Dfreview.Json (readJsonFile)

-- | The images of the test environment, by id.
data Images = Images
  { imagesRun :: Text
  -- ^ The image that builds and tests the delivered code.
  , imagesProxy :: Text
  -- ^ The image of the proxy that reaches the approved package sources.
  }
  deriving stock (Eq, Show)

-- | The ids of @sandbox\/images.json@, when the file can be read and both
-- look like an image id.
loadImages :: Root -> IO (Either Text Images)
loadImages root = do
  loaded <- try (readJsonFile path) :: IO (Either IOException (Either Text ImageFile))
  pure $ case loaded of
    Left problem -> Left (T.pack path <> ": " <> T.pack (show problem))
    Right (Left problem) -> Left problem
    Right (Right file)
      | not (imageId (imageFileRun file)) ->
          Left ("sandbox/images.json: the run image id is not sha256:<64 hex>: " <> imageFileRun file)
      | not (imageId (imageFileProxy file)) ->
          Left ("sandbox/images.json: the proxy image id is not sha256:<64 hex>: " <> imageFileProxy file)
      | otherwise -> Right (Images (imageFileRun file) (imageFileProxy file))
  where
    path = rootFile root "sandbox/images.json"

-- | The ids the file names, before they are checked.
data ImageFile = ImageFile
  { imageFileRun :: Text
  , imageFileProxy :: Text
  }

instance FromJSON ImageFile where
  parseJSON = withObject "test environment images" $ \o -> do
    run <- o .: "run" >>= idOf
    proxy <- o .: "proxy" >>= idOf
    pure (ImageFile run proxy)
    where
      idOf = withObject "image" (.: "id")

-- | Whether the text is @sha256:@ and 64 hexadecimal characters.
imageId :: Text -> Bool
imageId text = case T.stripPrefix "sha256:" text of
  Just digest -> T.length digest == 64 && T.all isHexDigit digest
  Nothing -> False
