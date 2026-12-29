-- | Documents whose page shows a reader without scripts none of their text:
-- one on Google Docs, of which Google gives the text at an address of its own
-- when anyone may read it, and a PDF in a repository on GitHub, of which
-- GitHub gives the file. The text of a PDF is read here wherever on the web
-- the file is.
module Dfreview.Page.Document (documentAddress, documentPage, pdfAddress, pdfPage) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Url (LinkKind (..), classifyLink)
import Dfreview.Http (Response (..), escapedPath, textAnswer)
import Dfreview.Pdf (isPdf, isPdfPath, pdfLimits, pdfText)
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

-- | The address at which GitHub gives the file of a PDF, given that of the
-- file's page; 'Nothing' for any other page.
pdfAddress :: Text -> Maybe Text
pdfAddress url = case classifyLink url of
  LinkBlob repo ref path
    | isPdfPath path -> Just ("https://github.com/" <> repo <> "/raw/" <> escapedPath (ref <> "/" <> path))
  _ -> Nothing

-- | An answer that is a PDF, by its first bytes, with the text of the PDF in
-- its place, or why there is none to read. Any other answer stays as it is.
pdfPage :: Response -> IO (Either Text Response)
pdfPage answer@Response{responseBody = body}
  | not (isPdf body) = pure (Right answer)
  | responseCut answer = pure (Left "the PDF is larger than the review reads")
  | otherwise = fmap (`textAnswer` answer) <$> pdfText pdfLimits body
