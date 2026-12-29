-- | A document on Google Docs. Its page shows a reader without scripts only
-- the title, and Google gives the text at an address of its own, when anyone
-- may read the document.
module Dfreview.Page.Document (documentAddress, documentPage) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Http (Response (..))
import Dfreview.Regex (Regex, capture, regexI)

-- | The address at which Google gives the text of a document, given that of
-- one of the document's pages; 'Nothing' for any other page.
documentAddress :: Text -> Maybe Text
documentAddress url = textOf <$> capture documentId url
  where
    textOf document = "https://docs.google.com/document/d/" <> document <> "/export?format=txt"

-- | The ID in the address of a document's page. A document published to the
-- web has a page of its own at @/d/e/@, which shows its text.
documentId :: Regex
documentId = regexI "^https?://docs\\.google\\.com/document/(?:u/\\d+/)?d/([\\w-]{2,})"

-- | The page of a document at this address with what Google answered as its
-- text; 'Nothing' when it answered with an error or with a web page, such as
-- one that asks for a sign-in.
documentPage :: Text -> Response -> Maybe Response
documentPage url answer
  | responseStatus answer == 200, not ("text/html" `T.isPrefixOf` responseContentType answer) = Just answer{responseUrl = url}
  | otherwise = Nothing
