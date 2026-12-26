-- | Whether a line that a test printed says that the test skipped its work.
--
-- A test that returns early because a node or a service is not reachable
-- often prints a sentence such as @skipping: no ledger is reachable@ and
-- then passes. The runner counts that pass, and the review reports it as a
-- printed skip as well.
--
-- A count is not a statement. @3 skipped@ is a runner's total, and
-- @skipped: 0@ says that nothing was skipped; neither says that the test
-- that printed it skipped its work. A word with no space in it is one word,
-- so @skip_serializing@ is not a skip, and @go test@'s place of a logged
-- line, as in @main_test.go:12: @, is not read. The line is read a word at
-- a time, so a line of any length costs no more than the words in it.
module Dfreview.Sandbox.Output.Counts.Skip (goPlace, saysSkipped) where

import Data.Char (isDigit, isSpace)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, located, matches, regex, replaceAll)

-- | Whether the line says that the test skipped its work.
saysSkipped :: Text -> Bool
saysSkipped line = any skips (withNeighbours wordsAt)
  where
    -- go test prints the place of a logged line before what the test logged
    text = replaceAll goPlace "" line
    wordsAt = [(at, at + T.length word, word) | (at, word, _) <- located wordPattern text]
    skips (before, (start, end, word), after) =
      isSkipWord word
        && not (countedBefore before start)
        && not (countedAfter end after)
    countedBefore before start = case before of
      Just (_, end, word) -> isNumber word && T.all isSpace (between end start)
      Nothing -> False
    countedAfter end after = case after of
      Just (start, _, word) -> isNumber word && matches countSeparator (between end start)
      Nothing -> False
    between from to = T.take (to - from) (T.drop from text)

-- | Each word with the word before it and the word after it, if any.
withNeighbours :: [(Int, Int, Text)] -> [(Maybe (Int, Int, Text), (Int, Int, Text), Maybe (Int, Int, Text))]
withNeighbours wordsAt = zip3 (Nothing : map Just wordsAt) wordsAt (map Just (drop 1 wordsAt) <> [Nothing])

-- | Whether the word is one of the forms of "skip" that a test prints.
isSkipWord :: Text -> Bool
isSkipWord word = T.toLower word `elem` ["skip", "skips", "skipped", "skipping"]

-- | Whether the word is a run of digits, which a count before or after a skip
-- word is.
isNumber :: Text -> Bool
isNumber word = not (T.null word) && T.all isDigit word

-- | A test's words.
wordPattern :: Regex
wordPattern = regex "[\\p{L}\\p{N}_]+"

-- | The text between a count and "skipped": a colon or an equals sign may
-- stand in it, as in @skipped: 0@ or @skipped=0@.
countSeparator :: Regex
countSeparator = regex "^\\s*[:=]?\\s*$"

-- | The place go test prints before a line that a test logged. The further
-- lines of the same message stand deeper under it.
goPlace :: Regex
goPlace = regex "^\\s*[\\w.-]+\\.go:\\d+: "
