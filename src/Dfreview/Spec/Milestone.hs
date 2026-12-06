-- | The criteria a milestone is judged by: those of its own section, and
-- those of the proposal-wide acceptance section that are set for it.
--
-- A criterion of the proposal-wide section belongs to the milestone it
-- names. One that the proposal says holds for every milestone is judged at
-- each. Any other is the whole grant's, and is judged with the proposal's
-- last milestone. A proposal with one milestone sets all of them for it.
-- Sentences about how the Fund decides are listed and never judged.
module Dfreview.Spec.Milestone
  ( Reading (..)
  , NotJudged (..)
  , readingCriteria
  , milestoneReading
  , bodyReading
  , linesText
  ) where

import Data.Char (toUpper)
import Data.List (unsnoc)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, allCaptures, regexI)
import Dfreview.Spec.Criteria (Entry (..), bodyDrafts, sectionDrafts, wideEntries, wideRest)
import Dfreview.Spec.Draft (Draft (..), firstOver, kept, maxCriterion, numbered, ranges)
import Dfreview.Spec.Find (Found (..), Matched (..))
import Dfreview.Spec.Labels (Label (..), labelOf)
import Dfreview.Spec.Page (Line (..), Page, leadOf)
import Dfreview.Spec.Plan (Plan (..), planOf)
import Dfreview.Spec.Process (isProcess)
import Dfreview.Spec.Reference (milestoneWord, numKey, numberPattern, severalNamed)
import Dfreview.Spec.Scope (Scope (..), scopeIn)
import Dfreview.Spec.Sections (Block (..), Layout (..), Section (..), within)
import Dfreview.Spec.Walk (sourceOf)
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
  , readingNotes :: [Text]
  }
  deriving stock (Eq, Show)

-- | A criterion of the proposal that this milestone is not judged by.
data NotJudged = NotJudged
  { notJudgedText :: Text
  , notJudgedLine :: Int
  , notJudgedEnd :: Int
  , notJudgedMilestones :: [Text]
  -- ^ The milestones it is set for; none when it is the whole grant's.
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
    , readingNotes = maybe [] (\d -> [overNote (draftLine d) "the issue body"]) over
    }
  where
    drafts = bodyDrafts page
    over = firstOver (kept Nothing drafts)

-- | The criteria of the milestone whose section was found.
milestoneReading :: Page -> Layout -> Found -> Reading
milestoneReading page layout found
  | not (null items) && isNothing over =
      Reading
        { readingItems = items
        , readingGeneral = general
        , readingGrant = numbered Nothing (ownAcceptance + length general) grant
        , readingNotJudged = notJudged
        , readingProcess = marked
        , readingNotes = map snd notes <> processNote
        }
  | otherwise =
      Reading
        { readingItems = []
        , readingGeneral = []
        , readingGrant = []
        , readingNotJudged = []
        , readingProcess = marked
        , -- the notes on where the criteria come from do not stay with a milestone that has none
          readingNotes = [note | (False, note) <- notes] <> processNote <> [noneNote]
        }
  where
    section = foundSection found
    replacement = sectionReplacement section
    reads
      | not (null (sectionNames section)) && foundMatched found == Title = sectionNames section
      | otherwise = [sectionNumber section]
    keys = Set.fromList (map numKey reads)
    mine number = Set.member (numKey number) keys
    name = case reads of
      [_] -> "Milestone " <> sectionNumber section
      _ -> severalNamed reads
    has = if length reads > 1 then "have" else "has"
    plan = planOf page layout
    final = fmap snd (unsnoc (planOrder plan))

    -- for each proposal-wide section: this milestone's own entries, and the rest with the scope over each line
    wide =
      [ (block, [e | e <- entries, mine (entryNumber e), entryStart e /= sectionStart section], rest)
      | block <- layoutWide layout
      , let entries = wideEntries page layout block
      , let rest = wideRest page block entries
      ]
    entryNotes =
      [ note
      | (block, own, _) <- wide
      , not (null own)
      , let at = linesText [(entryStart e, entryEnd e) | e <- own]
      , let note
              | replacement =
                  (False, capital at <> " of the proposal's \"" <> blockHeading block <> "\" section are for the " <> name <> " that an amendment replaced, and are left out.")
              | otherwise =
                  (True, name <> " also " <> has <> " acceptance criteria at " <> at <> ", in the proposal's \"" <> blockHeading block <> "\" section.")
      ]
    entryDraftsOf = if replacement then [] else concat [entryDrafts e | (_, own, _) <- wide, e <- own]
    sharedBlocks = [block | (block, _, rest) <- wide, not (null rest)]
    sharedAt = linesText [(blockStart b, blockEnd b) | b <- sharedBlocks]
    leads = Map.unions [leadScopes page plan block | block <- sharedBlocks]
    allShared = concat [rest | (_, _, rest) <- wide]
    -- One past the bound is not known to be about how the Fund decides:
    -- past the bound it may ask for work, so it stays a criterion.
    decides d = not (draftOver d) && isProcess (draftText d)
    process = filter decides allShared
    shared = filter (not . decides) allShared

    oneMilestone = not (null shared) && Set.size (planKeys plan) == 1
    closes = maybe False mine final
    scoped = [(d, fromMaybe (Named []) (maybe (Map.findWithDefault Nothing (draftLine d) leads) Just (scopeIn plan (draftText d)))) | d <- shared]
    every = if oneMilestone then [] else [d | (d, Every) <- scoped]
    named = if oneMilestone then [] else [d | (d, Named ns) <- scoped, any mine ns]
    grant = if oneMilestone then [] else [d | (d, Named []) <- scoped, closes]
    notJudged =
      if oneMilestone
        then []
        else
          [ NotJudged{notJudgedText = draftText d, notJudgedLine = draftLine d, notJudgedEnd = draftEnd d, notJudgedMilestones = ns}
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
    ownAcceptance = length [() | c <- items, criterionKind c == Acceptance]
    general = numbered Nothing ownAcceptance every
    marked = [c{criterionId = "P" <> T.pack (show i)} | (i, c) <- zip [1 :: Int ..] (numbered Nothing 0 process)]
    over = firstOver (kept title drafts <> kept Nothing shared)

    at ds = "at " <> linesText (ranges (kept Nothing ds))
    -- each note with whether it says where criteria come from
    notes =
      [ (False, "The proposal's section at " <> linesText [(sectionStart section, sectionEnd section)] <> " names " <> severalNamed (sectionNames section) <> ". Its criteria are read for " <> (if length reads > 1 then "each of them" else name) <> ".")
      | not (null (sectionNames section))
      ]
        <> entryNotes
        <> [(True, "The proposal has one milestone, so its acceptance criteria at " <> sharedAt <> " are this milestone's.") | oneMilestone]
        <> [ if replacement
               then (False, "The proposal's acceptance criteria " <> at named <> " are set for the " <> name <> " that an amendment replaced, and are left out.")
               else (True, "The proposal's acceptance criteria " <> at named <> " are set for " <> name <> ", so they are judged with it.")
           | not (null named)
           ]
        <> [(True, "The proposal says that its acceptance criteria " <> at every <> " hold for every milestone.") | not (null (kept Nothing every))]
        <> [ (True, "The proposal's acceptance criteria " <> at grant <> " are set for the whole grant, so the bot judges them with the proposal's last milestone, Milestone " <> fromMaybe "" final <> ".")
           | not (null (kept Nothing grant))
           ]
        <> [(True, notJudgedNote final notJudged) | not (null notJudged)]
        <> [ (False, "The amendment at lines " <> T.pack (show (blockStart b)) <> "-" <> T.pack (show (blockEnd b)) <> " (\"" <> blockHeading b <> "\") names " <> name <> ". Its text is not read as criteria.")
           | b <- layoutAmendments layout
           , blockStart b /= sectionStart section
           , not (b `within` sectionStart section)
           , any (\n -> any ((== numKey n) . numKey) (namedIn (blockHeading b))) reads
           ]
    processNote =
      [ (if length marked == 1 then "One sentence" else T.pack (show (length marked)) <> " sentences")
          <> " of the proposal's acceptance criteria at "
          <> (if null sharedBlocks then linesText [(blockStart b, blockEnd b) | b <- layoutWide layout] else sharedAt)
          <> (if length marked == 1 then " says" else " say")
          <> " how the Fund decides, not what is delivered. "
          <> (if length marked == 1 then "It is" else "They are")
          <> " listed and not checked."
      | not (null marked)
      ]
    noneNote = case over of
      Just d -> overNote (draftLine d) "the proposal"
      Nothing ->
        "The proposal's section for "
          <> name
          <> " ("
          <> linesText [(sectionStart section, sectionEnd section)]
          <> ") has no list or table of criteria, so no criterion of this milestone is judged, the proposal's criteria for every milestone included."

-- | The milestones a heading names, each with a milestone word or the
-- short @M@ before its number.
namedIn :: Text -> [Text]
namedIn = concat . allCaptures milestoneInHeading

milestoneInHeading :: Regex
milestoneInHeading = regexI ("\\b(?:" <> milestoneWord <> "\\s*#?\\s*|m(?=\\d))(" <> numberPattern <> ")\\b")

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
    whole = [x | x <- xs, null (notJudgedMilestones x)]
    groups = Map.elems (Map.fromListWith (flip (<>)) [(map numKey (notJudgedMilestones x), [x]) | x <- xs, not (null (notJudgedMilestones x))])
    at group = "at " <> linesText (joined [(notJudgedLine x, notJudgedEnd x) | x <- group])
    clauses =
      [ at whole <> " are set for the whole grant" <> maybe "" (", and the bot judges them with the proposal's last milestone, Milestone " <>) final
      | not (null whole)
      ]
        <> [at group <> " are set for " <> forWhom group | group <- groups]
    forWhom group = case Map.elems (Map.fromList [(numKey n, n) | x <- group, n <- notJudgedMilestones x]) of
      [one] -> "Milestone " <> one
      several -> severalNamed several
    joined = foldr joinUp []
      where
        joinUp (a, b) rest = case rest of
          (c, d) : more | c <= b + 1 -> (a, max b d) : more
          _ -> (a, b) : rest

-- | @"line 78"@, @"lines 301-304, 307-309"@.
linesText :: [(Int, Int)] -> Text
linesText spans = word <> " " <> T.intercalate ", " (map one spans)
  where
    word = case spans of
      [(a, b)] | a == b -> "line"
      _ -> "lines"
    one (a, b) = if a == b then T.pack (show a) else T.pack (show a) <> "-" <> T.pack (show b)

capital :: Text -> Text
capital text = maybe text (\(c, rest) -> T.cons (toUpper c) rest) (T.uncons text)

-- | For each line of a proposal-wide acceptance section, the scope that
-- the words over it give. The first line of a list item, and a labelled
-- line with text, take it from the paragraph or the label line right
-- before their list (@Each milestone is accepted when:@), else from the
-- nearest heading. Any other line takes the heading's.
leadScopes :: Page -> Plan -> Block -> Map Int (Maybe Scope)
leadScopes page plan block = finish (foldl' step start [blockStart block + 1 .. blockEnd block])
  where
    source = sourceOf page
    headingScope0 = scopeIn plan (blockHeading block)
    start = Lead{leadOut = Map.empty, leadHeading = headingScope0, leadLead = headingScope0, leadPara = [], leadItem = False, leadBlank = False}
    finish = leadOut
    put n scope l = l{leadOut = Map.insert n scope (leadOut l)}
    reset n l =
      (put n (leadHeading l) l){leadLead = leadHeading l, leadPara = [], leadItem = False, leadBlank = False}
    step l n = case source n of
      (_, Blank) -> l{leadBlank = True}
      (_, Heading h) -> reset n l{leadHeading = scopeIn plan (Md.headingText h)}
      (_, Rule) -> reset n l
      (_, TableHead _) -> reset n l
      (_, TableRest) -> reset n l
      (_, Bullet _) -> listed n True "" l
      (raw, Words) -> case labelOf False raw of
        Just label | not (T.null (labelRest label)) -> listed n False (T.strip raw) l
        label
          -- a line right under an item, or one indented after a blank line, goes on with the item
          | leadItem l && (not (leadBlank l) || leadOf raw > 0) && isNothing label -> (put n (leadHeading l) l){leadBlank = False}
          | otherwise ->
              let para = if leadBlank l || not (isNothing label) then [] else leadPara l
               in (put n (leadHeading l) l){leadPara = T.strip raw : para, leadItem = False, leadBlank = False}
    listed n bullet t l =
      let lead = case leadPara l of
            [] -> leadLead l
            para -> case scopeIn plan (T.take maxCriterion (Md.plain (T.unwords (reverse para)))) of
              Just scope -> Just scope
              Nothing -> leadHeading l
       in (put n lead l)
            { leadLead = lead
            , -- a labelled line that ends in a colon also introduces the list under it
              leadPara = [t | not bullet, ":" `T.isSuffixOf` t]
            , leadItem = True
            , leadBlank = False
            }

-- | What is carried over the lines of a proposal-wide section.
data Lead = Lead
  { leadOut :: Map Int (Maybe Scope)
  , leadHeading :: Maybe Scope
  -- ^ The scope of the nearest heading.
  , leadLead :: Maybe Scope
  -- ^ The scope that the items of the open list get.
  , leadPara :: [Text]
  -- ^ The lines of the paragraph before a list, the newest first.
  , leadItem :: Bool
  , leadBlank :: Bool
  }
