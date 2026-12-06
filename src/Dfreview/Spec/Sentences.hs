-- | Splitting prose into sentences. A period after an abbreviation, a single
-- letter or a dotted token does not end a sentence, so a criterion reads as a
-- reader reads it.
module Dfreview.Spec.Sentences (sentences) where

import Data.Char (isAlpha, isDigit, isUpper)
import Data.Text (Text)
import Data.Text qualified as T

-- | The sentences of a paragraph or a table cell.
sentences :: Text -> [Text]
sentences text = go (T.strip text)
  where
    go t =
      case sentenceEnd t of
        Nothing -> [t | not (T.null t)]
        Just i -> T.strip (T.take (i + 1) t) : go (T.strip (T.drop (i + 1) t))

sentenceEnd :: Text -> Maybe Int
sentenceEnd text = search 0
  where
    n = T.length text

    search i
      | i >= n - 1 = Nothing
      | endsSentence (T.index text i) && boundary i = Just i
      | otherwise = search (i + 1)

    endsSentence c = c == '.' || c == '!' || c == '?'

    boundary i =
      let after = T.drop (i + 1) text
          (spaces, rest) = T.span (== ' ') after
       in not (T.null spaces) && startsSentence rest && not (abbreviation i)

    startsSentence r = case T.uncons r of
      Just (c, _) -> isUpper c || isDigit c || c `elem` ("\"'“‘([*_`" :: String)
      Nothing -> False

    abbreviation i
      | T.index text i /= '.' = False
      | otherwise =
          let word = wordBefore i
           in T.any (== '.') word
                || T.length word == 1
                || T.toLower word `elem` abbreviations

    wordBefore i = T.takeWhileEnd (\c -> isAlpha c || c == '.') (T.take i text)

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
