-- | Splitting prose into sentences. A full stop after an abbreviation, a
-- single letter or a dotted token does not end a sentence, and neither
-- does one inside inline code, so a criterion reads as a reader reads it.
module Dfreview.Spec.Sentences (sentences) where

import Data.Char (isAscii, isLetter, isSpace)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown (Seen (..))
import Dfreview.Regex (Regex, located, regex)

-- | The sentences of a paragraph or a table cell, without the blanks
-- around each.
sentences :: Seen -> [Text]
sentences seen = filter (not . T.null) (map T.strip (cutAt 0 (starts (seenMasked seen)) (seenText seen)))

-- | A text cut at some places, which are counted from the text's start
-- and come in order. The first argument is the place the text starts at.
cutAt :: Int -> [Int] -> Text -> [Text]
cutAt _ [] text = [text]
cutAt from (place : more) text =
  let (before, after) = T.splitAt (place - from) text
   in before : cutAt place more after

-- | The places where a new sentence starts: after the blanks that follow
-- the end of the sentence before. The text is read once, front to back.
starts :: Text -> [Int]
starts masked = go 0 masked (located sentenceEnd masked)
  where
    -- @from@ is the place the rest of the text starts at
    go _ _ [] = []
    go from rest ((at, end, _) : more) =
      let (before, after) = T.splitAt (at - from) rest
          next = at + T.length end
       in [next | not ("." `T.isPrefixOf` end && abbreviation before)]
            <> go next (T.drop (T.length end) after) more

-- | The end of a sentence: a full stop, an exclamation mark or a question
-- mark, with any marks that close a quotation or a bracket, then blanks.
-- A capital letter or a digit must follow, after any opening marks.
sentenceEnd :: Regex
sentenceEnd = regex "[.!?][\"'”’)\\]*_]*\\s+(?=[\"'“‘(\\[*_`]*[A-Z0-9])"

-- | Whether the text before a full stop ends in a word that the full stop
-- is part of: one with a full stop inside (@e.g@, @U.S@), a single letter
-- (@J. Smith@), or a listed abbreviation (@approx. 20@). The word must
-- stand at the start, or after a blank, a bracket or a quotation mark.
abbreviation :: Text -> Bool
abbreviation before =
  not (T.null word)
    && maybe True (\(_, c) -> isSpace c || c `elem` ("([\"'“‘" :: String)) (T.unsnoc leading)
    && (T.any (== '.') word || T.length word == 1 || T.toLower word `elem` abbreviations)
  where
    word = T.takeWhileEnd (\c -> c == '.' || isAscii c && isLetter c) before
    leading = T.dropEnd (T.length word) before

abbreviations :: [Text]
abbreviations =
  [ "vs"
  , "cf"
  , "approx"
  , "incl"
  , "excl"
  , "esp"
  , "mr"
  , "mrs"
  , "ms"
  , "dr"
  , "prof"
  , "st"
  , "no"
  , "nr"
  , "fig"
  , "ca"
  ]
