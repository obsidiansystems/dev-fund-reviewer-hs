-- | Splitting prose into sentences. A full stop after an abbreviation, a
-- single letter or a dotted token does not end a sentence, and neither
-- does one inside inline code, so a criterion reads as a reader reads it.
module Dfreview.Spec.Sentences
  ( sentences
  , sentencesAt
  ) where

import Data.Char (isAscii, isAsciiUpper, isDigit, isLetter, isSpace, toLower)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown (Seen (..))

-- | The sentences of a paragraph or a table cell, without the blanks
-- around each.
sentences :: Seen -> [Text]
sentences = map snd . sentencesAt

-- | The sentences, each with the place of its first character in the
-- text, counted from 0.
sentencesAt :: Seen -> [(Int, Text)]
sentencesAt seen =
  [ (place + T.length (T.takeWhile isSpace piece), sentence)
  | (place, piece) <- cutAt 0 (starts (seenMasked seen)) (seenText seen)
  , let sentence = T.strip piece
  , not (T.null sentence)
  ]

-- | A text cut at some places, which are counted from the text's start
-- and come in order. The first argument is the place the text starts
-- at. Each piece comes with the place it starts at.
cutAt :: Int -> [Int] -> Text -> [(Int, Text)]
cutAt from [] text = [(from, text)]
cutAt from (place : more) text =
  let (before, after) = T.splitAt (place - from) text
   in (from, before) : cutAt place more after

-- | The places where a new sentence starts: after the blanks that follow
-- the end of the sentence before.
--
-- A sentence ends at a full stop, an exclamation mark or a question mark.
-- Marks that close a quotation or a bracket may follow it, then blanks
-- must, and the next sentence must start with a capital letter or a
-- digit, after any opening marks. A full stop after an abbreviation ends
-- none.
--
-- The text is read once, front to back. The walk carries the place of
-- the next character, the character before it, the letters and full stops
-- that stand right before it (the last one first), and the character
-- before those.
starts :: Text -> [Int]
starts = go 0 Nothing [] Nothing . T.unpack
  where
    go :: Int -> Maybe Char -> String -> Maybe Char -> String -> [Int]
    go _ _ _ _ [] = []
    go place previous word before (c : rest)
      | c `elem` (".!?" :: String)
      , (closing, afterClosing) <- span (`elem` ("\"'”’)]*_" :: String)) rest
      , (blanks@(_ : _), next) <- span isSpace afterClosing
      , startsSentence next
      , not (c == '.' && abbreviation word before) =
          place + 1 + length closing + length blanks : onward
      | otherwise = onward
      where
        onward
          | c == '.' || isAscii c && isLetter c = go (place + 1) (Just c) (c : word) (if null word then previous else before) rest
          | otherwise = go (place + 1) (Just c) [] Nothing rest
    startsSentence next = case dropWhile (`elem` ("\"'“‘([*_`" :: String)) next of
      c : _ -> isAsciiUpper c || isDigit c
      [] -> False

-- | Whether the word before a full stop makes the full stop part of it:
-- the word has a full stop inside (@e.g@, @U.S@), is a single letter
-- (@J. Smith@), or is a listed abbreviation (@approx. 20@). The word is
-- given with its last character first, and with the character before it.
-- It must stand at the start, or after a blank, a bracket or a quotation
-- mark.
abbreviation :: String -> Maybe Char -> Bool
abbreviation word before =
  not (null word)
    && maybe True (\c -> isSpace c || c `elem` ("([\"'“‘" :: String)) before
    && ('.' `elem` word || length word == 1 || T.pack (map toLower (reverse word)) `elem` abbreviations)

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
