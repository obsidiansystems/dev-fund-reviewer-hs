-- | A page for the tests that read one.
module Dfreview.Page.TestPage (textPage) where

import Data.Text (Text)
import Dfreview.Page (Page (..))

-- | The page at this address that shows this text and links to nothing.
textPage :: Text -> Text -> Page
textPage address text = Page{pageAddress = address, pageText = text, pageLinks = []}
