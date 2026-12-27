-- | The words of the notes on a milestone's criteria: where they stand,
-- and which of the proposal's criteria the milestone is not judged by.
module Dfreview.Spec.Notes
  ( NotJudged (..)
  , notJudgedNote
  , overNote
  , linesText
  , capital
  ) where

import Data.Char (toUpper)
import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Spec.Draft (joinRanges, maxCriterion)
import Dfreview.Spec.Reference (numKey, severalNamed)

-- | A criterion of the proposal that this milestone is not judged by.
data NotJudged = NotJudged
  { notJudgedText :: Text
  -- ^ What a reader sees of it, with each paragraph and each item nested
  -- under it on a line of its own.
  , notJudgedLine :: Int
  , notJudgedEnd :: Int
  , notJudgedMilestones :: [Text]
  -- ^ The milestones it is set for; none when it is the whole grant's.
  }
  deriving stock (Eq, Show)

-- | The note for a criterion past the bound.
overNote :: Int -> Text -> Text
overNote line place =
  "The criterion at line "
    <> T.pack (show line)
    <> " of "
    <> place
    <> " runs past "
    <> T.pack (show maxCriterion)
    <> " characters, the most the bot reads of one criterion, so none of this milestone's criteria is judged."

-- | The note on the criteria a milestone is not judged by: those for the
-- whole grant, with the last milestone that is judged by them, then those
-- for each set of milestones.
notJudgedNote :: Maybe Text -> [NotJudged] -> Text
notJudgedNote final xs = "The proposal's acceptance criteria " <> T.intercalate ", and those " clauses <> ", so they are not judged at this milestone."
  where
    (whole, withMilestones) = partition (null . notJudgedMilestones) xs
    groups = Map.elems (Map.fromListWith (flip (<>)) [(map numKey (notJudgedMilestones x), [x]) | x <- withMilestones])
    at group = "at " <> linesText (joinRanges [(notJudgedLine x, notJudgedEnd x) | x <- group])
    clauses =
      [ at whole <> " are set for the whole grant" <> maybe "" (", and the bot judges them with the proposal's last milestone, Milestone " <>) final
      | not (null whole)
      ]
        <> [at group <> " are set for " <> forWhom group | group <- groups]
    forWhom group = case Map.elems (Map.fromList [(numKey n, n) | x <- group, n <- notJudgedMilestones x]) of
      [one] -> "Milestone " <> one
      several -> severalNamed several

-- | @"line 78"@, @"lines 301-304, 307-309"@.
linesText :: [(Int, Int)] -> Text
linesText spans = word <> " " <> T.intercalate ", " (map one spans)
  where
    word = case spans of
      [(a, b)] | a == b -> "line"
      _ -> "lines"
    one (a, b) = let sa = T.pack (show a) in if a == b then sa else sa <> "-" <> T.pack (show b)

-- | A text with its first letter as a capital, to start a sentence with.
capital :: Text -> Text
capital text = maybe text (\(c, rest) -> T.cons (toUpper c) rest) (T.uncons text)
