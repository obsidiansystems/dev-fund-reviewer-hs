-- | STUB
module Dfreview.Page (pageText, htmlToText) where

import Data.Text (Text)
import Dfreview.Http (Http)

-- | The text a reader sees on a web page.
pageText :: Http -> Text -> IO (Either Text Text)
pageText = error "stub"

htmlToText :: Text -> Text
htmlToText = error "stub"
