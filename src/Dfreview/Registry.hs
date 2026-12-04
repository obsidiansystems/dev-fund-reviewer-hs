-- | STUB
module Dfreview.Registry (Published (..), versionHistory) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Dfreview.Http (Http)
import Dfreview.Types.Claim (Ecosystem)

data Published = Published {publishedVersion :: Text, publishedAt :: UTCTime}
  deriving stock (Eq, Show)

-- | Every version of a package with when it was published. 'Right []' when the registry has no such package.
versionHistory :: Http -> Ecosystem -> Text -> IO (Either Text [Published])
versionHistory = error "stub"
