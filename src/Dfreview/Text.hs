-- | Small helpers on text that several modules share.
module Dfreview.Text
  ( linesOf
  , lineRange
  , numberLines
  , numberLinesFrom
  , cut
  , plural
  , code
  , day
  , minute
  , sentenceList
  , lower
  , readAs
  ) where

import Data.Char (GeneralCategory (..), generalCategory)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Normalize (NormalizationMode (NFKD), normalize)
import Data.Time (UTCTime, defaultTimeLocale, formatTime)

-- | The lines of a text, whichever line ending it uses.
linesOf :: Text -> [Text]
linesOf = map (T.dropWhileEnd (== '\r')) . T.splitOn "\n"

-- | Lines @from@ to @to@ of a text, counted from 1, both included;
-- 'Nothing' when the text does not have them.
lineRange :: Int -> Int -> Text -> Maybe Text
lineRange from to text
  | from < 1 || to < from || to > length ls = Nothing
  | otherwise = Just (T.intercalate "\n" (take (to - from + 1) (drop (from - 1) ls)))
  where
    ls = linesOf text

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

-- | @plural 1 "comment" == "1 comment"@, @plural 3 "comment" == "3 comments"@
plural :: Int -> Text -> Text
plural n word = T.pack (show n) <> " " <> word <> (if n == 1 then "" else "s")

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

-- | @sentenceList ["a", "b", "c"] == "a, b and c"@
sentenceList :: [Text] -> Text
sentenceList = \case
  [] -> ""
  [x] -> x
  xs -> T.intercalate ", " (init xs) <> " and " <> last xs

-- | The text in lower case.
lower :: Text -> Text
lower = T.toLower

-- | A text as a reader sees it. Unicode's compatibility decomposition
-- turns a full-width, mathematical or ligature letter into the plain
-- letter it shows, and splits an accented letter into the letter and its
-- accent. Accents and other combining marks are then dropped, and so are
-- the format characters that show nothing, such as a zero-width space or
-- a soft hyphen.
readAs :: Text -> Text
readAs = T.filter shown . normalize NFKD
  where
    shown c = generalCategory c `notElem` [NonSpacingMark, SpacingCombiningMark, EnclosingMark, Format]
