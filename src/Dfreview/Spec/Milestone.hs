-- | The criteria a milestone is judged by: those of its own section, and
-- those of the proposal-wide acceptance section that are set for it.
--
-- A criterion of the proposal-wide section belongs to the milestone it
-- names. One that the proposal says holds for every milestone is judged at
-- each. Any other is the whole grant's, and is judged with the proposal's
-- last milestone. A proposal with one milestone sets all of them for it.
-- Sentences about how the Fund decides are listed and never judged. What
-- the proposal says of the milestone in paragraphs outside its lists is
-- shown and not judged.
module Dfreview.Spec.Milestone
  ( Reading (..)
  , NotJudged (..)
  , readingCriteria
  , milestoneReading
  , bodyReading
  , linesText
  ) where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.List (partition, sortOn, unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, allCaptures, regexI)
import Dfreview.Spec.Criteria (bodyDrafts, outsideLists, sectionDrafts)
import Dfreview.Spec.Draft (Draft (..), firstOver, kept, numbered, points, ranges)
import Dfreview.Spec.Find (Found (..), Matched (..))
import Dfreview.Spec.Leads (leadScopes)
import Dfreview.Spec.Notes (NotJudged (..), capital, linesText, notJudgedNote, overNote)
import Dfreview.Spec.Page (Page)
import Dfreview.Spec.Plan (Plan (..), planOf)
import Dfreview.Spec.Process (isProcess)
import Dfreview.Spec.Reference (milestoneWord, numKey, numberPattern, severalNamed)
import Dfreview.Spec.Scope (Scope (..), milestonesIn, scopeIn)
import Dfreview.Spec.Sections (Block (..), Layout (..), Section (..), within)
import Dfreview.Spec.Wide (Entry (..), wideEntries, wideRest)
import Dfreview.Text (isAre)
import Dfreview.Types.Milestone (Criterion (..), CriterionKind (..))

-- | What a proposal gives one milestone.
data Reading = Reading
  { readingItems :: [Criterion]
  -- ^ The section's own criteria, then the milestone's entries in the
  -- proposal-wide section and the proposal-wide criteria that name it.
  , readingGeneral :: [Criterion]
  -- ^ The criteria the proposal says hold for every milestone.
  , readingGrant :: [Criterion]
  -- ^ At the proposal's last milestone, the criteria for the whole grant.
  , readingNotJudged :: [NotJudged]
  -- ^ The criteria set for other milestones, or for the whole grant at a
  -- milestone that is not the last.
  , readingProcess :: [Criterion]
  -- ^ The sentences about how the Fund decides, as @P1@, @P2@, ...
  , readingOutside :: Maybe Text
  -- ^ What the proposal says of the milestone in paragraphs that gave no
  -- criterion, as one text. An issue body has none.
  , readingParts :: [(Int, Int)]
  -- ^ The lines outside the section that the milestone's own criteria
  -- and the grant's came from, as ranges in line order. They are part of
  -- the milestone's text.
  , readingNotes :: [Text]
  }
  deriving stock (Eq, Show)

-- | Everything the milestone is judged by, in the order it is numbered:
-- its own criteria, those for every milestone, those of the whole grant.
readingCriteria :: Reading -> [Criterion]
readingCriteria reading = readingItems reading <> readingGeneral reading <> readingGrant reading

-- | The criteria an issue body gives. One criterion past the bound leaves none.
bodyReading :: Page -> Reading
bodyReading page =
  Reading
    { readingItems = if isNothing over then numbered Nothing 0 drafts else []
    , readingGeneral = []
    , readingGrant = []
    , readingNotJudged = []
    , readingProcess = []
    , readingOutside = Nothing
    , readingParts = []
    , readingNotes = maybe [] (\d -> [overNote (draftLine d) "the issue body"]) over
    }
  where
    drafts = bodyDrafts page
    over = firstOver (kept Nothing drafts)

-- | The criteria of the milestone whose section was found.
milestoneReading :: Page -> Layout -> Found -> Reading
milestoneReading page layout found
  | not (null items) && isNothing over = fullReading
  | otherwise = emptyReading
  where
    fullReading =
      Reading
        { readingItems = items
        , readingGeneral = general
        , readingGrant = numbered Nothing (ownAcceptance + length general) grant
        , readingNotJudged = notJudged
        , readingProcess = marked
        , readingOutside = outside
        , readingParts = sortOn fst (entryParts <> sharedParts <> ranges (kept Nothing ((if replacement then [] else named) <> grant)))
        , readingNotes = map snd notes <> processNote marked sharedBlocks sharedAt (layoutWide layout)
        }
    emptyReading =
      Reading
        { readingItems = []
        , readingGeneral = []
        , readingGrant = []
        , readingNotJudged = []
        , readingProcess = marked
        , readingOutside = outside
        , readingParts = []
        , -- the notes on where the criteria come from do not stay with a milestone that has none
          readingNotes = [note | (False, note) <- notes] <> processNote marked sharedBlocks sharedAt (layoutWide layout) <> [noneNote]
        }
    section = foundSection found
    replacement = sectionReplacement section
    -- the milestones the section is read for: all that its heading names,
    -- when the heading's title and not a number tied it to the issue
    readFor
      | not (null (sectionNames section)) && foundMatched found == Title = sectionNames section
      | otherwise = [sectionNumber section]
    keys = Set.fromList (map numKey readFor)
    mine number = Set.member (numKey number) keys
    name = case readFor of
      [_] -> "Milestone " <> sectionNumber section
      _ -> severalNamed readFor
    has = if length readFor > 1 then "have" else "has"
    plan = planOf page layout
    final = fmap snd (unsnoc (planOrder plan))

    withEntries = [(block, wideEntries page layout block) | block <- layoutWide layout]
    -- for each proposal-wide section: this milestone's own entries, and the rest with the scope over each line
    wide =
      [ (block, [e | e <- entries, mine (entryNumber e), entryStart e /= sectionStart section], wideRest page block entries)
      | (block, entries) <- withEntries
      ]
    entryNotes =
      [ note
      | (block, own, _) <- wide
      , not (null own)
      , let place = linesText [(entryStart e, entryEnd e) | e <- own]
      , let note
              | replacement =
                  (False, capital place <> " of the proposal's \"" <> blockHeading block <> "\" section are for the " <> name <> " that an amendment replaced, and are left out.")
              | otherwise =
                  (True, name <> " also " <> has <> " acceptance criteria at " <> place <> ", in the proposal's \"" <> blockHeading block <> "\" section.")
      ]
    ownEntries = if replacement then [] else [e | (_, own, _) <- wide, e <- own]
    entryDraftsOf = concatMap entryDrafts ownEntries
    entryParts = [(entryStart e, entryEnd e) | e <- ownEntries]
    sharedParts = if oneMilestone then [(blockStart b, blockEnd b) | b <- sharedBlocks] else []
    sharedBlocks = [block | (block, _, rest) <- wide, not (null rest)]
    sharedAt = linesText [(blockStart b, blockEnd b) | b <- sharedBlocks]
    leads = Map.unions [leadScopes page plan block | block <- sharedBlocks]
    allShared = concat [rest | (_, _, rest) <- wide]
    -- One past the bound is not known to be about how the Fund decides:
    -- past the bound it may ask for work, so it stays a criterion.
    decides d = not (draftOver d) && isProcess (draftText d)
    (process, shared) = partition decides allShared

    oneMilestone = not (null shared) && Set.size (planKeys plan) == 1
    closes = maybe False mine final
    -- the scope a criterion's own words give, else that of the words over its line, else none
    scopeOf d = fromMaybe (Named []) (scopeIn plan (draftText d) <|> Map.findWithDefault Nothing (draftLine d) leads)
    scoped = [(d, scopeOf d) | d <- shared]
    every = if oneMilestone then [] else [d | (d, Every) <- scoped]
    named = if oneMilestone then [] else [d | (d, Named ns) <- scoped, any mine ns]
    grant = if oneMilestone then [] else [d | (d, Named []) <- scoped, closes]
    notJudged =
      if oneMilestone
        then []
        else
          [ NotJudged
              { notJudgedText = T.intercalate "\n" (points d)
              , notJudgedLine = draftLine d
              , notJudgedEnd = draftEnd d
              , notJudgedMilestones = ns
              }
          | (d, Named ns) <- scoped
          , not (any mine ns)
          , not (null ns && closes)
          ]

    extra =
      entryDraftsOf
        <> (if oneMilestone then shared else [])
        <> (if replacement then [] else named)
    drafts = sectionDrafts page layout section <> extra
    title = Just (sectionTitle section)
    items = numbered title 0 drafts
    ownAcceptance = length (filter ((== Acceptance) . criterionKind) items)
    general = numbered Nothing ownAcceptance every
    marked = [c{criterionId = "P" <> T.pack (show i)} | (i, c) <- zip [1 :: Int ..] (numbered Nothing 0 process)]
    over = firstOver (kept title drafts <> kept Nothing shared)

    -- A milestone's section can stand in a proposal-wide one, and is then
    -- read as both, so each paragraph counts once.
    outside = case nubOrd (outsideOf (sectionStart section + 1, sectionEnd section) <> outsideWide) of
      [] -> Nothing
      said -> Just (T.unwords (map snd said))
    outsideOf = outsideLists page (Set.fromList [n | d <- drafts <> allShared, n <- [draftLine d .. draftEnd d]])
    outsideWide =
      [ paragraph
      | not replacement
      , (block, entries) <- withEntries
      , paragraph <- outsideOf (blockStart block + 1, blockEnd block)
      , any mine (milestonesOf entries paragraph)
      ]
    -- in a proposal-wide section a paragraph is of the milestone whose
    -- entry it stands in, or else of those it names
    milestonesOf entries (line, text) = case [entryNumber e | e <- entries, entryStart e <= line, line <= entryEnd e] of
      [] -> milestonesIn plan text
      around -> around

    -- each note with whether it says where criteria come from
    notes =
      [ (False, "The proposal's section at " <> linesText [(sectionStart section, sectionEnd section)] <> " names " <> severalNamed (sectionNames section) <> ". Its criteria are read for " <> (if length readFor > 1 then "each of them" else name) <> ".")
      | not (null (sectionNames section))
      ]
        <> entryNotes
        <> [(True, "The proposal has one milestone, so its acceptance criteria at " <> sharedAt <> " are this milestone's.") | oneMilestone]
        <> [ if replacement
               then (False, "The proposal's acceptance criteria " <> criteriaAt named <> " are set for the " <> name <> " that an amendment replaced, and are left out.")
               else (True, "The proposal's acceptance criteria " <> criteriaAt named <> " are set for " <> name <> ", so they are judged with it.")
           | not (null named)
           ]
        <> [(True, "The proposal says that its acceptance criteria " <> criteriaAt every <> " hold for every milestone.") | not (null (kept Nothing every))]
        <> [ (True, "The proposal's acceptance criteria " <> criteriaAt grant <> " are set for the whole grant, so the bot judges them with the proposal's last milestone, Milestone " <> fromMaybe "" final <> ".")
           | not (null (kept Nothing grant))
           ]
        <> [(True, notJudgedNote final notJudged) | not (null notJudged)]
        <> [ (False, "The amendment at lines " <> T.pack (show (blockStart b)) <> "-" <> T.pack (show (blockEnd b)) <> " (\"" <> blockHeading b <> "\") names " <> name <> ". Its text is not read as criteria.")
           | b <- layoutAmendments layout
           , blockStart b /= sectionStart section
           , not (b `within` sectionStart section)
           , any (\n -> any ((== numKey n) . numKey) (namedIn (blockHeading b))) readFor
           ]
    noneNote = case over of
      Just d -> overNote (draftLine d) "the proposal"
      Nothing ->
        "The proposal's section for "
          <> name
          <> " ("
          <> linesText [(sectionStart section, sectionEnd section)]
          <> ") has no list or table of criteria, so no criterion of this milestone is judged, the proposal's criteria for every milestone included."

criteriaAt :: [Draft] -> Text
criteriaAt ds = "at " <> linesText (ranges (kept Nothing ds))

processNote :: [Criterion] -> [Block] -> Text -> [Block] -> [Text]
processNote marked sharedBlocks sharedAt wideBlocks
  | null marked = []
  | otherwise =
      [ countWord
          <> " of the proposal's acceptance criteria at "
          <> place
          <> " "
          <> verb
          <> " how the Fund decides, not what is delivered, and "
          <> isAre n
          <> " not checked."
      ]
  where
    n = length marked
    countWord = if n == 1 then "One sentence" else T.pack (show n) <> " sentences"
    verb = if n == 1 then "says" else "say"
    place = if null sharedBlocks then linesText [(blockStart b, blockEnd b) | b <- wideBlocks] else sharedAt

-- | The milestones a heading names, each with a milestone word or the
-- short @M@ before its number.
namedIn :: Text -> [Text]
namedIn = concat . allCaptures milestoneInHeading

milestoneInHeading :: Regex
milestoneInHeading = regexI ("\\b(?:" <> milestoneWord <> "\\s*#?\\s*|m(?=\\d))(" <> numberPattern <> ")\\b")
