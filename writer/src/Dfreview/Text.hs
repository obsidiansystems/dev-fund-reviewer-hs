-- | Small helpers on text that several modules share.
module Dfreview.Text
  ( linesOf
  , joinedLines
  , isFence
  , squashedLines
  , oneLine
  , firstLine
  , lineRange
  , numberLines
  , numberLinesFrom
  , cut
  , cutMiddle
  , firstWithin
  , plural
  , wasWere
  , isAre
  , code
  , day
  , minute
  , isoSeconds
  , sentenceList
  , firstToLast
  , upTo
  , more
  , mentioned
  , onlyCommand
  , failureLine
  , isHex
  , showText
  ) where

import Control.Exception (SomeException, fromException)
import Data.List (find, unsnoc)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Network.HTTP.Client qualified as Client

-- | The lines of a text, whichever line ending it uses.
linesOf :: Text -> [Text]
linesOf = map (T.dropWhileEnd (== '\r')) . T.splitOn "\n"

-- | The lines of a text as a shell reads them: one that ends in a backslash
-- goes on with the next, unless the next opens or closes a code block. Each
-- is given as the lines it is written on, without the backslashes that join
-- them.
joinedLines :: Text -> [[Text]]
joinedLines = foldr glue [] . linesOf
  where
    glue line ((next : others) : rest)
      | Just start <- T.stripSuffix "\\" line, not (isFence next) = (start : next : others) : rest
    glue line rest = [line] : rest

-- | Whether a line opens or closes a fenced code block.
isFence :: Text -> Bool
isFence line =
  let trimmed = T.stripStart line
   in "```" `T.isPrefixOf` trimmed || "~~~" `T.isPrefixOf` trimmed

-- | A text without the white space that only lays it out: each run of it in
-- a line is one space, and a line that holds nothing else is left out.
squashedLines :: Text -> Text
squashedLines = T.intercalate "\n" . filter (not . T.null) . map oneLine . T.lines

-- | A text on one line, with one blank between its words.
oneLine :: Text -> Text
oneLine = T.unwords . T.words

-- | The first line of a text, up to its first line feed or carriage return.
firstLine :: Text -> Text
firstLine = T.takeWhile (\c -> c /= '\n' && c /= '\r')

-- | Lines @from@ to @to@ of a text, counted from 1, both included;
-- 'Nothing' when the text does not have them.
lineRange :: Int -> Int -> Text -> Maybe Text
lineRange from to text
  | from < 1 || to < from = Nothing
  | otherwise =
      let n = to - from + 1
          selected = take n (drop (from - 1) (linesOf text))
       in if length selected == n
            then Just (T.intercalate "\n" selected)
            else Nothing

-- | A text with its line numbers in front, as the model is shown it, so
-- that the model can cite lines.
numberLines :: Text -> Text
numberLines = numberLinesFrom 1

-- | Like 'numberLines', for a part of a text whose first line is line @n@
-- of the whole, so that the numbers shown are the ones a claim cites.
numberLinesFrom :: Int -> Text -> Text
numberLinesFrom first text = T.intercalate "\n" (zipWith number [first ..] (linesOf text))
  where
    number n line = T.justifyRight 5 ' ' (T.pack (show n)) <> "| " <> line

-- | At most @n@ characters, with an ellipsis where the text was cut.
cut :: Int -> Text -> Text
cut n text
  | T.length text <= n = text
  | otherwise = T.take (n - 1) text <> "…"

-- | Like 'cut', but the ellipsis takes the place of the middle, so that a text
-- that was cut keeps its last @end@ characters too.
cutMiddle :: Int -> Int -> Text -> Text
cutMiddle n end text
  | T.length text <= n = text
  | otherwise = cut (n - end) text <> T.takeEnd end text

-- | The first of these texts with at most @n@ characters, or the last
-- argument where none is that short.
firstWithin :: Int -> [Text] -> Text -> Text
firstWithin n texts short = fromMaybe short (find ((<= n) . T.length) texts)

-- | @plural 1 "comment" == "1 comment"@, @plural 3 "comment" == "3 comments"@
plural :: Int -> Text -> Text
plural n word = T.pack (show n) <> " " <> word <> (if n == 1 then "" else "s")

-- | @wasWere 1 == "was"@, @wasWere 3 == "were"@
wasWere :: Int -> Text
wasWere n = if n == 1 then "was" else "were"

-- | @isAre 1 == "is"@, @isAre 3 == "are"@
isAre :: Int -> Text
isAre n = if n == 1 then "is" else "are"

-- | Inline code in Markdown. What a submission or the model wrote is shown
-- this way, so that nothing in it is read as Markdown.
code :: Text -> Text
code text = "`" <> T.replace "`" "'" text <> "`"

-- | @2026-10-28@
day :: UTCTime -> Text
day = T.pack . formatTime defaultTimeLocale "%F"

-- | @2026-10-28 10:01 UTC@
minute :: UTCTime -> Text
minute = T.pack . formatTime defaultTimeLocale "%F %R UTC"

-- | @2026-10-28T10:01:30Z@: an ISO time in whole seconds, a fraction of a
-- second dropped.
isoSeconds :: UTCTime -> Text
isoSeconds = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

-- | @sentenceList ["a", "b", "c"] == "a, b and c"@
sentenceList :: [Text] -> Text
sentenceList = \case
  [] -> ""
  [x] -> x
  xs -> T.intercalate ", " (init xs) <> " and " <> last xs

-- | Names that follow each other, by the first and the last of them:
-- @firstToLast ["A2", "A3", "A4"] == "A2 to A4"@. One alone is given as it is.
firstToLast :: [Text] -> Text
firstToLast names = case (names, unsnoc names) of
  (first : _ : _, Just (_, final)) -> first <> " to " <> final
  _ -> T.concat names

-- | Names as one sentence lists them: the first @n@, and the rest counted
-- in the words given for their number.
upTo :: Int -> (Int -> Text) -> [Text] -> Text
upTo n counted names = sentenceList (take n names <> [counted left | left > 0])
  where
    left = length names - n

-- | @more 3 == "3 more"@
more :: Int -> Text
more n = T.pack (show n) <> " more"

-- | Names as one sentence lists them: the first eight, and how many more.
mentioned :: [Text] -> Text
mentioned = upTo 8 more

-- | Whether a comment is only a command, such as @/vote@ or
-- @/verify \@login@: a word that starts with a slash, and after it nothing
-- but logins. A @/wrong@ mark says more, since it names a line of the bot's
-- report.
onlyCommand :: Text -> Bool
onlyCommand body = case T.words body of
  command : names -> "/" `T.isPrefixOf` command && all ("@" `T.isPrefixOf`) names
  [] -> False

-- | The first line of what a failure shows. The HTTP client shows the
-- request before the reason, over many lines, so of a request that failed
-- this is the reason alone, such as @ResponseTimeout@. A reason that holds
-- what the server sent is given by its name alone, since this line reaches
-- the model outside a @<data>@ block.
failureLine :: SomeException -> Text
failureLine failure = T.pack . takeWhile (/= '\n') $ case fromException failure of
  Just (Client.HttpExceptionRequest _ why) -> case why of
    Client.InvalidStatusLine _ -> "InvalidStatusLine"
    Client.InvalidHeader _ -> "InvalidHeader"
    Client.TooManyRedirects _ -> "TooManyRedirects"
    _ -> show why
  _ -> show failure

-- | Whether a text is exactly this many lower-case hex digits, as a hash or
-- an id is written.
isHex :: Int -> Text -> Bool
isHex count text = T.length text == count && T.all (`T.elem` "0123456789abcdef") text

-- | A value as 'show' writes it.
showText :: Show a => a -> Text
showText = T.pack . show
