-- | Reading a web page as the text a person sees on it.
--
-- The checks job and the verify job open the same page, so they must read
-- the same words. Markup is parsed with @tagsoup@: script and style content
-- is dropped, block boundaries become line breaks, entities are decoded, and
-- whitespace is collapsed. The title is kept, since a page that a script
-- builds, such as a video's, may hold no other words. A page that is not
-- text, or that did not answer with a success status, is an error in words.
module Dfreview.Page (pageText, answeredPage, htmlToText) where

import Data.Char (toLower)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TEE
import Dfreview.Http (Http, Response (..), httpGet)
import Text.HTML.TagSoup (Tag (..), parseTags)

-- | The address that answered, after redirects, and the text a reader sees
-- on a web page, read through 'httpGet'.
pageText :: Http -> Text -> IO (Either Text (Text, Text))
pageText http url = fmap (>>= answeredPage) (httpGet http url)

-- | What a reader sees of an answer: the address that answered, after
-- redirects, and the text of the page there.
answeredPage :: Response -> Either Text (Text, Text)
answeredPage response = (,) (responseUrl response) <$> pageOfResponse response

pageOfResponse :: Response -> Either Text Text
pageOfResponse response
  | status < 200 || status > 299 = Left (statusWords status)
  | otherwise = case mediaType (responseContentType response) of
      "text/html" -> Right (htmlToText body)
      "application/xhtml+xml" -> Right (htmlToText body)
      kind
        | "text/" `T.isPrefixOf` kind -> Right body
        | kind == "application/json" -> Right body
        | "+json" `T.isSuffixOf` kind -> Right body
        | kind == "application/xml" -> Right body
        | "+xml" `T.isSuffixOf` kind -> Right body
        | T.null kind -> Right body
        | otherwise -> Left ("the page is not text (" <> kind <> ")")
  where
    status = responseStatus response
    body = decodeBody response

-- | The media type alone: @text/html; charset=utf-8@ gives @text/html@.
mediaType :: Text -> Text
mediaType =
  T.toLower
    . T.strip
    . T.takeWhile (/= ';')
    . T.strip

decodeBody :: Response -> Text
decodeBody = TE.decodeUtf8With TEE.lenientDecode . responseBody

statusWords :: Int -> Text
statusWords status
  | status == 401 = "the page needs a sign-in (401)"
  | status == 403 = "the page refused the read (403)"
  | status == 404 = "the page was not found (404)"
  | status == 410 = "the page is gone (410)"
  | status >= 500 = "the page failed with status " <> T.pack (show status)
  | otherwise = "the page answered with status " <> T.pack (show status)

-- | The text a reader sees of an HTML page, its title included: no tags, no
-- script or style content, each block on its own line, entities decoded,
-- whitespace collapsed.
htmlToText :: Text -> Text
htmlToText =
  T.intercalate "\n"
    . filter (not . T.null)
    . map squashLine
    . T.lines
    . T.pack
    . renderTags
    . parseTags
    . T.unpack

squashLine :: Text -> Text
squashLine = T.unwords . T.words . T.replace "\xa0" " "

-- | The text of the tags, with a line break where a block starts or ends.
renderTags :: [Tag String] -> String
renderTags = go Nothing
  where
    go Nothing (tag : rest) = case tag of
      TagOpen name _
        | lower name `elem` skippedTags -> go (Just (lower name)) rest
        | lower name `elem` blockTags -> '\n' : go Nothing rest
      TagClose name
        | lower name `elem` blockTags -> '\n' : go Nothing rest
      TagText value -> value <> go Nothing rest
      _ -> go Nothing rest
    go Nothing [] = []
    go (Just skipped) (tag : rest) = case tag of
      TagClose name | lower name == skipped -> go Nothing rest
      _ -> go (Just skipped) rest
    go (Just _) [] = []

-- | Elements whose content a reader does not see. The head is not one of
-- them, since a page may leave its closing tag out: of what stands in it,
-- only these and the title hold text.
skippedTags :: [String]
skippedTags = ["script", "style", "template"]

-- | Elements that start or end a line of the page's text.
blockTags :: [String]
blockTags =
  [ "address"
  , "article"
  , "aside"
  , "blockquote"
  , "body"
  , "br"
  , "dd"
  , "details"
  , "div"
  , "dl"
  , "dt"
  , "fieldset"
  , "figcaption"
  , "figure"
  , "footer"
  , "form"
  , "h1"
  , "h2"
  , "h3"
  , "h4"
  , "h5"
  , "h6"
  , "header"
  , "hr"
  , "html"
  , "li"
  , "main"
  , "nav"
  , "ol"
  , "p"
  , "pre"
  , "section"
  , "summary"
  , "table"
  , "tbody"
  , "td"
  , "tfoot"
  , "th"
  , "thead"
  , "title"
  , "tr"
  , "ul"
  ]

lower :: String -> String
lower = map toLower
