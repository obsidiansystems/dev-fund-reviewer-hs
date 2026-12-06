-- | The criteria of a milestone's section and of an issue body.
--
-- A section is read by its labels ("Dfreview.Spec.Walk"). Where that gives
-- nothing, its list is read as a plain list of deliverables
-- ("Dfreview.Spec.Bare"). A section that is a row of a table gives the
-- criteria of the row's cells ("Dfreview.Spec.Tables").
module Dfreview.Spec.Criteria
  ( sectionDrafts
  , bodyDrafts
  ) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Dfreview.Spec.Bare (bareBullets, labelUnderItem)
import Dfreview.Spec.Draft (Draft (..))
import Dfreview.Spec.Page (Page (..), lineCount)
import Dfreview.Spec.Sections (Layout (..), Section (..), SectionStyle (..), within)
import Dfreview.Spec.Tables (tableDrafts)
import Dfreview.Spec.Walk (sourceOf, walk)
import Dfreview.Types.Milestone (CriterionKind (..))

-- | The criteria of a section. Under the proposal-wide acceptance heading
-- every one is an acceptance criterion.
sectionDrafts :: Page -> Layout -> Section -> [Draft]
sectionDrafts page layout section
  | accept = [d{draftKind = Acceptance} | d <- drafts]
  | otherwise = drafts
  where
    accept = any (`within` sectionStart section) (layoutWide layout)
    source = sourceOf page
    from = sectionStart section + 1
    to = sectionEnd section
    drafts = case sectionStyle section of
      TableRow -> case Map.lookup (sectionStart section) (pageTableLines page) of
        Just table -> tableDrafts table (Just (sectionStart section))
        Nothing -> []
      _ ->
        -- a list whose first criteria label is nested under an item is read as a plain list
        let walked
              | not accept && labelUnderItem source from to = []
              | otherwise = walk source from to (if accept then Just Acceptance else Nothing) Set.empty
         in if null walked then bareBullets source from to True else walked

-- | The criteria an issue body lists: those of the whole body, read as one
-- section.
bodyDrafts :: Page -> [Draft]
bodyDrafts page = if null walked then bareBullets source 1 to False else walked
  where
    source = sourceOf page
    to = lineCount page
    walked
      | labelUnderItem source 1 to = []
      | otherwise = walk source 1 to Nothing Set.empty
