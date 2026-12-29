-- | Reading a web page as the text a person sees on it.
--
-- The checks job and the verify job open the same page, so they must read
-- the same words. Markup is parsed with @tagsoup@: script and style content
-- is dropped, block boundaries become line breaks, entities are decoded, and
-- whitespace is collapsed. The title is kept, since a page that a script
-- builds may hold no other words. A page that is not text, or that did not
-- answer with a success status, is an error in words. The page of a video on
-- YouTube is its title, its channel, its day and its description, that of a
-- post on X its words, its author and its day, and that of a document on
-- Google Docs its text, as the sites give them. A PDF is read as the text of
-- its pages, also by the address of its page on GitHub.
module Dfreview.Page (Page (..), readPage, openPage, oembedAddress, videoPage, answeredPage, htmlToText) where

import Data.Aeson (FromJSON (..), decodeStrict', withObject, (.:))
import Data.Char (toLower)
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TEE
import Dfreview.Checks.Url (withoutSection)
import Dfreview.Http (Http, Response (..), addressAt, httpGet, readAddress, textAnswer)
import Dfreview.Page.Document (documentAddress, documentPage, pdfAddress, pdfPage)
import Dfreview.Page.Post (postAddress, postPage)
import Dfreview.Page.Video (videoDetails)
import Dfreview.Regex (Regex, capture, regexI)
import Dfreview.Steps (andThen)
import Dfreview.Text (squashedLines)
import Text.HTML.TagSoup (Tag (..), parseTags)

-- | A web page as a reader sees it.
data Page = Page
  { pageAddress :: Text
  -- ^ The address that answered, after redirects.
  , pageText :: Text
  -- ^ The text that a reader sees on it.
  , pageLinks :: [Text]
  -- ^ The https addresses that the page links to, in its order and each once,
  -- without the section of a page that a link names after the @#@.
  }
  deriving stock (Eq, Show)

-- | A web page, read through 'openPage'. That gives the title and the
-- channel of a video on YouTube, and the day and the description follow them
-- from the video's own page.
readPage :: Http -> Text -> IO (Either Text Page)
readPage http url = do
  opened <- openPage http url `andThen` pdfPage
  traverse withDetails (opened >>= answeredPage)
  where
    withDetails page = case capture videoId url of
      Nothing -> pure page
      Just video -> do
        -- in English, so that the day reads the same wherever the review runs
        watched <- httpGet http ("https://www.youtube.com/watch?hl=en&v=" <> video)
        pure page{pageText = T.intercalate "\n" (pageText page : either (const []) (videoDetails . decodeBody) watched)}

-- | GET a web page. A video's page on YouTube may name no video to a reader
-- without scripts, and answers also when there is no such video, so the site
-- is asked about the video first. X is asked for a post in the same way,
-- since the post's page shows such a reader nothing, and Google for the text
-- of a document. When the site does not say, the page is opened like any
-- other. For the page of a PDF on GitHub the file is opened, since the page
-- holds none of its words.
openPage :: Http -> Text -> IO (Either Text Response)
openPage http url
  | Just address <- oembedAddress url = askedAt address (fmap Right . videoPage url)
  | Just address <- postAddress url = askedAt address (postPage url)
  | Just address <- documentAddress url = askedAt address (fmap Right . documentPage url)
  | otherwise = opened
  where
    opened = httpGet http (fromMaybe url (pdfAddress url))
    askedAt address page = httpGet http address >>= maybe opened pure . either (const Nothing) page

-- | The oEmbed address at which YouTube tells what a video is, given the
-- address of the video's page; 'Nothing' for any other page.
oembedAddress :: Text -> Maybe Text
oembedAddress url = ("https://www.youtube.com/oembed?format=json&url=https://youtu.be/" <>) <$> capture videoId url

-- | The ID in the address of a video's page on YouTube. The page opens also
-- when something follows the ID's 11 characters, such as a slash, but asked
-- with that the site says that there is no such video.
videoId :: Regex
videoId = regexI "^https?://(?:(?:(?:www|m)\\.)?youtube\\.com/(?:watch\\?(?:[^#]*&)?v=|live/|shorts/)|youtu\\.be/)([\\w-]{1,11})"

-- | The page of a video, given its address and what YouTube answered about
-- it: the title and the channel, or that there is no such video. It answers
-- 400 for an ID that no video can have, such as one that lost a letter.
-- 'Nothing' when the answer says neither, as for a video that only some may
-- see or that other pages may not show.
videoPage :: Text -> Response -> Maybe Response
videoPage url answer = case responseStatus answer of
  200 -> titled <$> decodeStrict' (responseBody answer)
  404 -> Just page
  400 -> Just page{responseStatus = 404}
  _ -> Nothing
  where
    page = answer{responseUrl = url}
    titled video = textAnswer (videoTitle video <> "\n" <> videoChannel video) page

-- | What YouTube tells of a video.
data Video = Video
  { videoTitle :: Text
  , videoChannel :: Text
  }

instance FromJSON Video where
  parseJSON = withObject "Video" $ \o -> Video <$> o .: "title" <*> o .: "author_name"

-- | What a reader sees of an answer, or why there is nothing to read.
answeredPage :: Response -> Either Text Page
answeredPage response
  | status < 200 || status > 299 = Left (statusWords status)
  | otherwise = case mediaType (responseContentType response) of
      "text/html" -> Right markup
      "application/xhtml+xml" -> Right markup
      kind
        | "text/" `T.isPrefixOf` kind -> Right plain
        | kind == "application/json" -> Right plain
        | "+json" `T.isSuffixOf` kind -> Right plain
        | kind == "application/xml" -> Right plain
        | "+xml" `T.isSuffixOf` kind -> Right plain
        | T.null kind -> Right plain
        | otherwise -> Left ("the page is not text (" <> kind <> ")")
  where
    status = responseStatus response
    body = decodeBody response
    plain = Page{pageAddress = responseUrl response, pageText = body, pageLinks = []}
    markup = plain{pageText = htmlToText body, pageLinks = linksAt (pageAddress plain) body}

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
htmlToText = squashedLines . T.pack . renderTags . parseTags . T.unpack

-- | The https addresses to which the links of a page with this address and this
-- HTML lead, as 'pageLinks' gives them. The HTML is read again for them, so that
-- a page kept for its text alone does not keep its tags too.
linksAt :: Text -> Text -> [Text]
linksAt address html = maybe [] secure (readAddress address)
  where
    secure page = nubOrd (filter ("https://" `T.isPrefixOf`) (map withoutSection (mapMaybe (addressAt page) links)))
    links = [T.strip (T.pack link) | TagOpen name attributes <- parseTags (T.unpack html), lower name == "a", (key, link) <- attributes, lower key == "href"]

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
