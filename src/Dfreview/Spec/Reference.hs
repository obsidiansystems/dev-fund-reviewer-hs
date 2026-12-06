-- | The PRs an issue names and the milestone its title names. Both are read from the
-- issue's own words, so that the spec loader knows what to look for before it reads
-- GitHub.
module Dfreview.Spec.Reference
  ( proposalPrs
  , proposalPr
  , milestoneNumber
  , numKey
  , compareNumbers
  ) where

import Data.List (nub)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown (visible)
import Dfreview.Regex (Regex, allCaptures, matches, regexI)
import Text.Read (readMaybe)

-- | The PRs an issue names: the @#N@ of its title first, then every
-- @canton-dev-fund\/pull\/N@ or @canton-dev-fund\/issues\/N@ link its body shows.
-- Each number appears once, at most three.
proposalPrs :: Text -> Text -> [Int]
proposalPrs title body =
  take 3 (nub (titlePrs <> bodyPrs))
  where
    titlePrs = concatMap (mapMaybe readInt) (take 1 (allCaptures (regexI "#(\\d+)") title))
    bodyPrs =
      concatMap (mapMaybe readInt) (allCaptures (regexI "canton-dev-fund/(?:pull|issues)/(\\d+)") (visible body))

-- | The first PR an issue names, which is the one the loader reads first.
proposalPr :: Text -> Text -> Maybe Int
proposalPr title body = listToMaybe (proposalPrs title body)

readInt :: Text -> Maybe Int
readInt = readMaybe . T.unpack

-- | A milestone word with its number, ignoring case: @"Milestone"@, the misspelt
-- @"Mileston"@, @"Phase"@, @"Stage"@, @"Tranche"@ and the short @"M"@ before digits.
milestoneWord :: Text
milestoneWord = "(?:mileston(?:e)?s?|phase|stage|tranche|m)"

numberPattern :: Text
numberPattern = "[A-LN-Z]?\\d+(?:\\.\\d+)?[a-z]?"

-- | The number of the one milestone a title names, as @"2"@ or @"3b"@; 'Nothing'
-- when it names several milestones or none.
milestoneNumber :: Text -> Maybe Text
milestoneNumber title
  | matches several title = Nothing
  | otherwise = case nub (map numKey numbers) of
      [one] -> Just one
      _ -> Nothing
  where
    numbers = concat (allCaptures (regexI mention) title)
    mention = "\\b" <> milestoneWord <> "\\s*#?\\s*(" <> numberPattern <> ")"

-- | A range or a list after the first number names several milestones: @"1-3"@,
-- @"1 and 2"@, @"M1\/M2"@, @"1, 2"@. An amount or a year after a comma is not one.
several :: Regex
several =
  regexI
    ( "\\b"
        <> milestoneWord
        <> "\\s*#?\\s*"
        <> numberPattern
        <> "\\s*(?:,\\s*(?:and\\s+)?|[-–—]|\\.\\.|/|&|\\band\\b|\\bto\\b|\\bthrough\\b)\\s*"
        <> "(?:(?:mileston(?:e)?s?|phase|stage|tranche)\\s*)?m?\\s*#?\\s*"
        <> "[A-LN-Z]?\\d{1,2}(?:\\.\\d+)?[a-z]?\\s*(?:$|[:.\\-–—(])"
    )

-- | @"01.2"@ is @"1.2"@ and @"3B"@ is @"3b"@, so two writings of one number compare equal.
numKey :: Text -> Text
numKey number = T.intercalate "." (map partKey (T.splitOn "." number))
  where
    partKey part =
      let (digits, rest) = T.span (\c -> c >= '0' && c <= '9') part
       in if T.null rest && not (T.null digits)
            then maybe part (T.pack . show) (readMaybe (T.unpack digits) :: Maybe Int)
            else T.toLower part

-- | Milestone numbers in reading order: @"2"@ before @"10"@, @"3a"@ before @"3b"@,
-- @"1.2"@ before @"1.10"@.
compareNumbers :: Text -> Text -> Ordering
compareNumbers a b = compare (parts a) (parts b)
  where
    parts = map part . T.splitOn "."
    part p =
      let (digits, rest) = T.span (\c -> c >= '0' && c <= '9') p
          n = fromMaybe 0 (readMaybe (T.unpack digits) :: Maybe Int)
       in (n, T.toLower rest)
