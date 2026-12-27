-- | The bot's memory of a milestone issue: one hidden line of its own
-- comment on the issue. It has no database; this module reads and writes
-- that line.
module Dfreview.State
  ( stateLine
  , parseStateLine
  , withState
  , readState
  , findBotComment
  , chargedToday
  , recordRun
  , refundRun
  ) where

import Data.Aeson (eitherDecode', encode)
import Data.ByteString.Lazy qualified as BL
import Data.Char (ord)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, formatTime)
import Dfreview.Config (commentMarker)
import Dfreview.GitHub (Comment (..))
import Dfreview.Text (firstLine, linesOf)
import Dfreview.Types.State
import Dfreview.Write.Check (withoutRefused)
import Numeric (showHex)

-- | The state line as the bot writes it: a hidden JSON object in an HTML comment.
stateLine :: BotState -> Text
stateLine state = "<!-- dfreview:state " <> hiddenJson (TE.decodeUtf8 (BL.toStrict (encode state))) <> " -->"

-- | The characters that could close the HTML comment, become a mention or
-- a reference, or break the line, escaped as @\\uXXXX@ (a solidus as
-- @\\/@): @< > & @ # /@ and U+2028, U+2029.
hiddenJson :: Text -> Text
hiddenJson = T.concatMap escape
  where
    escape '/' = "\\/"
    escape c
      | c `elem` ['<', '>', '&', '@', '#', '\x2028', '\x2029'] = T.pack ("\\u" <> pad (showHex (ord c) ""))
      | otherwise = T.singleton c
    pad digits = replicate (4 - length digits) '0' <> digits

-- | The state line as a bot comment's second line, or nothing when it is
-- not one: a line that holds one of the characters 'stateLine' escapes, raw,
-- is not as the bot writes it, and is refused before it is read as JSON.
parseStateLine :: Text -> Maybe BotState
parseStateLine line = do
  json <- stateJsonOf line
  if T.any rawInState json
    then Nothing
    else case eitherDecode' (BL.fromStrict (encodeUtf8 json)) of
      Right state -> Just state
      Left _ -> Nothing

-- | Whether a character of the line is one the bot would have escaped.
rawInState :: Char -> Bool
rawInState c = c `elem` ['<', '>', '&', '@', '#', '\x2028', '\x2029']

stateJsonOf :: Text -> Maybe Text
stateJsonOf line = case T.stripPrefix prefix line of
  Just rest | T.isSuffixOf " -->" rest, T.isSuffixOf "}" (T.dropEnd 4 rest) -> Just (T.dropEnd 4 rest)
  _ -> Nothing
  where
    prefix = "<!-- dfreview:state "

-- | A whole comment: the marker, the state line, then the body.
withState :: BotState -> Text -> Text
withState state body = T.intercalate "\n" (marker : stateLine state : rest)
  where
    marker = commentMarker
    rest = case linesOf body of
      (first : more) | first == marker -> more
      _ -> linesOf body

-- | The state in a bot comment's body, when it is for this issue.
readState :: Int -> Text -> Maybe BotState
readState issue body = case linesOf body of
  (marker : stateLineText : _)
    | marker == commentMarker ->
        do
          state <- parseStateLine stateLineText
          if stateIssue state == issue then Just state else Nothing
  _ -> Nothing

-- | The bot's comment on an issue: the oldest one by the bot's login that
-- starts with the marker. A person can edit it, so it comes back as the bot
-- writes it: with line feeds alone, since an edit in a browser can end its
-- lines in CRLF, and without the lines the writer refuses, one of which can
-- stand where the state is read.
findBotComment :: Text -> [Comment] -> Maybe Comment
findBotComment botLogin comments =
  case filter isBotComment comments of
    [] -> Nothing
    botComments -> Just (asWritten (foldr1 older botComments))
  where
    older a b = if commentId a <= commentId b then a else b
    asWritten comment = comment{commentBody = withoutRefused (T.replace "\r\n" "\n" (commentBody comment))}
    isBotComment comment =
      T.toLower (commentAuthor comment) == T.toLower botLogin
        && firstLine (commentBody comment) == commentMarker

-- | Charged runs of this UTC day that were not refunded.
chargedToday :: UTCTime -> BotState -> Int
chargedToday now state =
  length
    [ entry
    | entry <- stateRuns state
    , entryCharged entry
    , not (entryRefunded entry)
    , utcDay (entryAt entry) == utcDay now
    ]

-- | A run recorded: its entry replaces the one with the same run id, and
-- the runs older than seven days and past the 150 kept are dropped.
recordRun :: RunEntry -> BotState -> BotState
recordRun entry state =
  state
    { stateRuns =
        take keepRuns (reverse (dropOld (reverse (entry : filter ((/= entryRun entry) . entryRun) (stateRuns state)))))
    }
  where
    keepRuns = 150
    dropOld = filter (\e -> diffUTCTime (entryAt entry) (entryAt e) <= 7 * 86400)

-- | A run refunded: the grantee is not charged for it after all. A run that
-- was not charged is marked too, so that the start sees that its review was
-- given back.
refundRun :: Int -> BotState -> BotState
refundRun runId state =
  state
    { stateRuns =
        [ if entryRun entry == runId then entry{entryRefunded = True} else entry
        | entry <- stateRuns state
        ]
    }

-- | A time as its UTC day: @2026-10-28@.
utcDay :: UTCTime -> Text
utcDay = T.pack . formatTime defaultTimeLocale "%F"
