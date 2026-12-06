-- | Splitting prose into sentences. A period after an abbreviation, a single
-- letter or a dotted token does not end a sentence, so a criterion reads as a
-- reader reads it.
module Dfreview.Spec.Sentences (sentences) where

import Data.Char (isAlpha, isDigit, isUpper, toLower)
import Data.Text (Text)
import Data.Text qualified as T

-- | The sentences of a paragraph or a table cell.
sentences :: Text -> [Text]
sentences = filter (not . T.null) . map (T.strip . T.pack) . split [] [] . T.unpack . T.strip

-- | One pass over the characters. The first argument holds the sentence
-- read so far, and the second the letters and full stops that stand right
-- before the next character, both with their last character first.
split :: String -> String -> String -> [String]
split sentence _ [] = [reverse sentence]
split sentence word (c : rest)
  | endsSentence c word rest = reverse (c : sentence) : split [] [] (dropWhile (== ' ') rest)
  | isAlpha c || c == '.' = split (c : sentence) (c : word) rest
  | otherwise = split (c : sentence) [] rest

-- | Whether a character ends a sentence: it is a full stop, an
-- exclamation mark or a question mark, spaces follow it, and the next
-- sentence starts after them. A full stop after an abbreviation ends none.
endsSentence :: Char -> String -> String -> Bool
endsSentence c word rest
  | c `notElem` (".!?" :: String) = False
  | otherwise = case span (== ' ') rest of
      (_ : _, next : _) -> startsSentence next && not (c == '.' && abbreviation word)
      _ -> False
  where
    startsSentence next = isUpper next || isDigit next || next `elem` ("\"'“‘([*_`" :: String)

-- | Whether the word before a full stop makes the full stop part of it:
-- the word has a full stop inside (@e.g@), is one letter, or is a listed
-- abbreviation. The word is given with its last character first.
abbreviation :: String -> Bool
abbreviation word =
  '.' `elem` word
    || length word == 1
    || T.pack (map toLower (reverse word)) `elem` abbreviations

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
