-- | Finding the section of the milestone that an issue names.
--
-- Sections are tried by kind: the headings that the Fund's tracker cuts
-- issues from, then other headings, then table rows. Within a kind, a
-- section that has the milestone's number and its title wins, then a title
-- that only one heading or row has, then the number. Where an amendment
-- replaced the milestone's section, the replacement is the section.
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
sectionOf page layout want = case pickIn (filter (not . underWide) originals <> added) <|> pickIn (filter underWide originals) of
  Nothing -> NoSection
  Just (Left guess) -> Guess guess
  Just (Right (s, matched)) ->
    let replacement = if sectionReplacement s then Nothing else replacementOf s
     in Tied
          Found
            { foundSection = fromMaybe s replacement
            , foundMatched = matched
            , foundReplaced = fmap (const s) replacement
            }
  where
    (replacements, originals) = partition sectionReplacement (layoutSections layout)
    replacementOf s = find ((== numKey (sectionNumber s)) . numKey . sectionNumber) replacements
    underWide s = any (`within` sectionStart s) (layoutWide layout)
    -- a milestone that an amendment adds has no original
    added = [r | r <- replacements, not (any ((== numKey (sectionNumber r)) . numKey . sectionNumber) originals)]

    -- the title that the tracker cuts from a heading that names several milestones, which its issue carries
    cut s = case (sectionStyle s, sectionNames s) of
      (TrackerHeading, _ : _) -> trackerTitle (lineAt page (sectionStart s))
      _ -> Nothing
    -- the replacement's title names the milestone as well as the title it replaced
    titled s =
      sameTitle (Just (sectionTitle s)) (refTitle want)
        || sameTitle (cut s) (refTitle want)
        || sameTitle (fmap sectionTitle (replacementOf s)) (refTitle want)

    pickIn pool = go Nothing [TrackerHeading, OtherHeading, TableRow]
      where
        go guess [] = fmap Left guess
        go guess (style : more) =
          let candidates = filter ((== style) . sectionStyle) pool
              numbered = case refNumber want of
                Nothing -> []
                Just number ->
                  -- the milestone's own heading first, then the copies of one that names several
                  let (own, shared) = partition (null . sectionNames) (filter ((== numKey number) . numKey . sectionNumber) candidates)
                   in own <> shared
              byTitle = filter titled candidates
              -- the sections of one heading or row are on the same lines
              oneTitle = case byTitle of
                first : rest | all ((== sectionStart first) . sectionStart) rest -> Just first
                _ -> Nothing
           in case (find (`elem` byTitle) numbered, oneTitle, guess, numbered) of
                (Just both, _, _, _) -> Just (Right (both, NumberAndTitle))
                (_, Just one, _, _) -> Just (Right (one, Title))
                -- after a guess, a section of a later kind is tied by its title only
                (_, _, Just _, _) -> go guess more
                (_, _, _, first : _)
                  | not (null (sectionNames first)) && any ((/= sectionStart first) . sectionStart) numbered ->
                      go (Just numbered) more
                  | otherwise -> Just (Right (first, Number))
                _ -> go guess more
