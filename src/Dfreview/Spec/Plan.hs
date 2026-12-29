-- | What the bot knows of a proposal's milestones when it reads for whom a
-- proposal-wide criterion is set: which milestones the proposal has, in
-- what order, and with what words it writes them.
module Dfreview.Spec.Plan
  ( Plan (..)
  , planOf
  ) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sortBy, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, regexI)
import Dfreview.Spec.Page (Page)
import Dfreview.Spec.Reference (compareNumbers, milestoneWord, numKey)
import Dfreview.Spec.Sections (Layout (..), Section (..), SectionStyle (..), sectionWord, within)

-- | A proposal's milestones.
data Plan = Plan
  { planKeys :: Set Text
  -- ^ The number of each milestone section outside the proposal-wide
  -- sections, as 'numKey' writes it. An @M@ with a number names a
  -- milestone only where the proposal has that milestone.
  , planOrder :: [Text]
  -- ^ The proposal's milestones, the lowest number first. A table row
  -- inside another milestone's section is that milestone's, and is none
  -- of these.
  , planWords :: Map Text (Set Text)
  -- ^ The word other than "milestone" that a milestone's section is
  -- written with (@## Phase 2: ...@), under the milestone's number.
  , planRange :: Regex
  -- ^ @each milestone after@, @every phase up to@: the start of a range
  -- of milestones, at the end of a text.
  , planFinal :: Regex
  -- ^ @the final milestone@, @the last phase@.
  , planEvery :: Regex
  -- ^ @each milestone@, @all of the phases@, @per milestone@, and at the
  -- start of a text @A milestone is delivered when@ or
  -- @Milestones are accepted when@.
  }

-- | Read a proposal's milestones from its sections.
planOf :: Page -> Layout -> Plan
planOf page layout =
  Plan
    { planKeys = Set.fromList (map (numKey . sectionNumber) own)
    , planOrder = sortBy compareNumbers (Map.elems (Map.fromList [(numKey (sectionNumber s), sectionNumber s) | s <- milestones]))
    , planWords = wordsOf
    , planRange =
        regexI
          ( "\\b(?:each|every|all)\\s+(?:of\\s+)?(?:the\\s+)?(?:[a-z]+\\s+)?(?:"
              <> anyWord
              <> ")\\s+(after|following|from|since|starting\\s+(?:with|from|at)|beginning\\s+(?:with|at)"
              <> "|before|until|till|up\\s+to|through)\\s+\\z"
          )
    , planFinal = regexI ("\\b(?:final|last)\\s+(?:" <> T.intercalate "|" ("milestone" : used) <> ")\\b")
    , planEvery =
        regexI
          ( "\\b(?:each|every|all|per)\\s+(?:of\\s+)?(?:the\\s+)?(?:[a-z]+\\s+)?(?:"
              <> anyWord
              <> ")\\b|\\A\\W*(?:a\\s+)?(?:"
              <> anyWord
              <> ")\\s+(?:is|are|will\\s+be|shall\\s+be)\\s+(?:considered\\s+|deemed\\s+)?"
              <> "(?:delivered|completed?|accepted|done)\\b"
          )
    }
  where
    own = [s | s <- layoutSections layout, not (any (`within` sectionStart s) (layoutWide layout))]
    milestones = [s | (s, around) <- enclosing own, not (rowInside s around)]
    -- a row of a table under "### Milestone 4" with another number, as a
    -- "Tranche payout" column gives it: a row of that milestone
    rowInside s around =
      sectionStyle s == TableRow && any ((/= numKey (sectionNumber s)) . numKey . sectionNumber) around
    wordsOf =
      Map.fromListWith
        Set.union
        [(numKey (sectionNumber s), Set.singleton word) | s <- milestones, Just word <- [sectionWord page s]]
    used = nubOrd (concatMap Set.toList (Map.elems wordsOf))
    -- "milestone", and "phase", "stage" or "tranche" where the sections are written with them
    anyWord = T.intercalate "|" (milestoneWord : map (<> "s?") used)

-- | Each section with the sections of headings that it lies inside.
enclosing :: [Section] -> [(Section, [Section])]
enclosing = go [] . sortOn sectionStart
  where
    -- @open@ holds the heading sections that start before this one and
    -- may still reach it
    go _ [] = []
    go open (s : rest) =
      let reaching = filter (\h -> sectionStart s <= sectionEnd h) open
          around = filter (\h -> sectionStart h < sectionStart s) reaching
       in (s, around) : go ([s | sectionStyle s /= TableRow] <> reaching) rest
