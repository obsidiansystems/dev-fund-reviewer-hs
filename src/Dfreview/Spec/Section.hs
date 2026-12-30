-- | One milestone's place in a proposal, and a heading with its lines.
module Dfreview.Spec.Section
  ( SectionStyle (..)
  , Section (..)
  , copies
  , Block (..)
  , within
  ) where

import Data.Text (Text)

-- | How a section was written.
data SectionStyle
  = -- | A heading that the Fund's tracker cuts an issue from.
    TrackerHeading
  | -- | Another heading, or a line in bold.
    OtherHeading
  | -- | One row of a table with a milestone column and a criteria column.
    TableRow
  | -- | An item of a numbered list that a sentence on milestones introduces.
    ListItem
  deriving stock (Eq, Show)

-- | One milestone's place in a proposal. Lines are counted from 1 and both
-- ends are included; a table row is one line.
data Section = Section
  { sectionNumber :: Text
  -- ^ The milestone's number as written: @"2"@, @"3b"@.
  , sectionTitle :: Text
  -- ^ What follows the number, without its separator.
  , sectionStart :: Int
  , sectionEnd :: Int
  , sectionStyle :: SectionStyle
  , sectionNames :: [Text]
  -- ^ Every milestone that the heading or row names, when it names more
  -- than one; empty otherwise.
  , sectionReplacement :: Bool
  -- ^ Whether an amendment wrote this section to replace the milestone's
  -- original one. Either its heading says so (@Replacement Milestone 1@,
  -- @Milestone 2 (Amended)@), or it stands under a heading that names an
  -- amendment.
  }
  deriving stock (Eq, Show)

-- | A heading and its lines, to the line before the next heading at its
-- level or above.
data Block = Block
  { blockStart :: Int
  , blockEnd :: Int
  , blockHeading :: Text
  }
  deriving stock (Eq, Show)

-- | Whether a line lies in a block, under its heading.
within :: Block -> Int -> Bool
within block line = blockStart block < line && line <= blockEnd block

-- | One section for each milestone that a heading or a row names.
copies :: [Text] -> Section -> [Section]
copies names s = [s{sectionNumber = number, sectionNames = sharedNames} | number <- names]
  where
    sharedNames = if length names > 1 then names else []
