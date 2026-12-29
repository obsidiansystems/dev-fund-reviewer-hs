-- | The day and the description of a video on YouTube. The video's page shows
-- them only to a reader with scripts, for whom it holds them as JSON.
module Dfreview.Page.Video (videoDetails) where

import Control.Applicative (optional)
import Control.Monad (mfilter)
import Data.Aeson (FromJSON (..), Object, decodeStrict', withObject, (.:))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Regex (Regex, matches, regex)
import Text.HTML.TagSoup (Tag (..), parseTags)

-- | The day and the description that a video's page holds, or the one of them
-- that it holds. A page in any other form, such as one that asks about
-- cookies, gives none. A day without a year, such as "Streamed live 2 hours
-- ago", is left out, since the page is read again before the comment is
-- written and then says something else.
videoDetails :: Text -> [Text]
videoDetails page =
  [ detail
  | TagText script <- parseTags page
  , [_, json] <- [T.splitOn "var ytInitialData = " script]
  , Just watched <- [decodeStrict' (TE.encodeUtf8 (T.dropWhileEnd (/= '}') json))]
  , Just detail <- [mfilter (matches year) (watchedDay watched), watchedDescription watched]
  ]

-- | The year of a day.
year :: Regex
year = regex "\\d{4}"

-- | What a video's page holds of the lines below the video.
data Watched = Watched
  { watchedDay :: Maybe Text
  -- ^ When the video was published or streamed, in YouTube's words.
  , watchedDescription :: Maybe Text
  -- ^ What its channel says of it.
  }

instance FromJSON Watched where
  parseJSON = withObject "video page" $ \o -> do
    parts <- o .: "contents" >>= (.: "twoColumnWatchNextResults") >>= (.: "results") >>= (.: "results") >>= (.: "contents")
    -- each part is an object with one field, its name
    let named = mconcat parts :: Object
    day <- optional (named .: "videoPrimaryInfoRenderer" >>= (.: "dateText") >>= (.: "simpleText"))
    description <- optional (named .: "videoSecondaryInfoRenderer" >>= (.: "attributedDescription") >>= (.: "content"))
    pure Watched{watchedDay = day, watchedDescription = description}
