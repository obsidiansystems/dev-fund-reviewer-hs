-- | STUB
module Dfreview.State
  ( stateLine, parseStateLine, withState, readState, findBotComment
  , chargedToday, recordRun, refundRun
  ) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Dfreview.GitHub (Comment)
import Dfreview.Types.State

-- | @<!-- dfreview:state {...} -->@
stateLine :: BotState -> Text
stateLine = error "stub"

parseStateLine :: Text -> Maybe BotState
parseStateLine = error "stub"

-- | A whole comment: the marker, the state line, then the body.
withState :: BotState -> Text -> Text
withState = error "stub"

-- | The state in a bot comment's body, when it is for this issue.
readState :: Int -> Text -> Maybe BotState
readState = error "stub"

-- | The bot's comment on an issue: the oldest one by the bot's login that starts with the marker.
findBotComment :: Text -> [Comment] -> Maybe Comment
findBotComment = error "stub"

-- | Charged runs of this UTC day that were not refunded.
chargedToday :: UTCTime -> BotState -> Int
chargedToday = error "stub"

recordRun :: RunEntry -> BotState -> BotState
recordRun = error "stub"

refundRun :: Int -> BotState -> BotState
refundRun = error "stub"
