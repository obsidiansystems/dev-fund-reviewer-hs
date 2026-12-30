-- | Finding the section of the milestone that an issue names.
--
-- Sections are tried by kind: the headings that the Fund's tracker cuts
-- issues from, then other headings, then table rows, then the items of a
-- numbered list. Within a kind, a section that has the milestone's number
-- and its title wins, then a title that only one heading, row or item has,
-- then the number. Where an amendment replaced the milestone's section, the
-- replacement is the section.
module Dfreview.Spec.Find
  ( Matched (..)
  , Found (..)
  , Tie (..)
  , sectionOf
  , findSection
  ) where

import Control.Applicative ((<|>))
import Data.List (find, partition)
import Data.Maybe (fromMaybe)
import Dfreview.Spec.Page (Page, lineAt)
import Dfreview.Spec.Reference (numKey, sameTitle)
import Dfreview.Spec.Sections (Layout (..), Section (..), SectionStyle (..), within)
import Dfreview.Spec.Sections.Tracker (trackerTitle)
import Dfreview.Spec.Title (MilestoneRef (..))

-- | What tied a section to the issue's milestone.
data Matched = NumberAndTitle | Title | Number
  deriving stock (Eq, Show)

-- | The section of a milestone.
data Found = Found
  { foundSection :: Section
  , foundMatched :: Matched
  , foundReplaced :: Maybe Section
  -- ^ The original section, when 'foundSection' is its replacement.
  }
  deriving stock (Eq, Show)

-- | How the search for a milestone's section ended.
data Tie
  = Tied Found
  | -- | Several headings or rows each name the milestone with others, and
    -- its number alone does not say which is meant.
    Guess [Section]
  | NoSection
  deriving stock (Eq, Show)

-- | The section of the milestone, when the page ties one to it without a guess.
findSection :: Page -> Layout -> MilestoneRef -> Maybe Found
findSection page layout want = case sectionOf page layout want of
  Tied found -> Just found
  _ -> Nothing

-- | The section of the milestone, or the sections its number leaves a
-- guess between.
sectionOf :: Page -> Layout -> MilestoneRef -> Tie
sectionOf page layout want = toTie (pickIn primary <|> pickIn fallback)
  where
    (wide, nonWide) = partition underWide originals
    primary = nonWide <> added
    fallback = wide

    toTie Nothing = NoSection
    toTie (Just (Left guess)) = Guess guess
    toTie (Just (Right (s, matched))) = Tied (toFound s matched)

    toFound s matched =
      let replacement = resolveReplacement s
       in Found
            { foundSection = fromMaybe s replacement
            , foundMatched = matched
            , foundReplaced = s <$ replacement
            }

    resolveReplacement s = if sectionReplacement s then Nothing else replacementOf s

    (replacements, originals) = partition sectionReplacement (layoutSections layout)
    sectionKey = numKey . sectionNumber
    replacementOf s = find ((== sectionKey s) . sectionKey) replacements
    underWide s = any (`within` sectionStart s) (layoutWide layout)
    hasOriginal r = any ((== sectionKey r) . sectionKey) originals
    -- a milestone that an amendment adds has no original
    added = filter (not . hasOriginal) replacements

    pickIn pool = tryStyle Nothing [TrackerHeading, OtherHeading, TableRow, ListItem]
      where
        -- the title that the tracker cuts from a heading that names several milestones, which its issue carries
        cut s = case (sectionStyle s, sectionNames s) of
          (TrackerHeading, _ : _) -> trackerTitle (lineAt page (sectionStart s))
          _ -> Nothing
        -- the replacement's title names the milestone as well as the title it replaced
        titled s =
          sameTitle (Just (sectionTitle s)) (refTitle want)
            || sameTitle (cut s) (refTitle want)
            || sameTitle (fmap sectionTitle (replacementOf s)) (refTitle want)
        numberedIn candidates = case refNumber want of
          Nothing -> []
          Just number ->
            -- the milestone's own heading first, then the copies of one that names several
            let (own, shared) = partition (null . sectionNames) (filter ((== numKey number) . sectionKey) candidates)
             in own <> shared
        uniqueTitle (first : rest) | all ((== sectionStart first) . sectionStart) rest = Just first
        uniqueTitle _ = Nothing
        tryStyle guess [] = fmap Left guess
        tryStyle guess (style : more) =
          let candidates = filter ((== style) . sectionStyle) pool
              numbered = numberedIn candidates
              byTitle = filter titled candidates
              oneTitle = uniqueTitle byTitle
           in case (find (`elem` byTitle) numbered, oneTitle, guess, numbered) of
                (Just both, _, _, _) -> Just (Right (both, NumberAndTitle))
                (_, Just one, _, _) -> Just (Right (one, Title))
                -- after a guess, a section of a later kind is tied by its title only
                (_, _, Just _, _) -> tryStyle guess more
                (_, _, _, first : _)
                  | not (null (sectionNames first)) && any ((/= sectionStart first) . sectionStart) numbered ->
                      tryStyle (Just numbered) more
                  | otherwise -> Just (Right (first, Number))
                _ -> tryStyle guess more
