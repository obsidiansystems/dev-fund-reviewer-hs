-- | Which criteria of a proposal-wide acceptance section a milestone is judged by.
--
-- An item that names this milestone applies to it. An item that says it
-- holds for every milestone applies to each. Any other item applies to
-- the grant as a whole, and is judged only at the proposal's last
-- milestone. Items that apply to another milestone are kept aside and
-- not judged.
--
-- The proposal's last milestone is the one with the highest number. A row
-- of a table inside another milestone's section is not a milestone of the
-- proposal, whatever number it holds.
module Dfreview.Spec.Scope
  ( Scoped (..)
  , scope
  ) where

import Data.List (nub, sortBy)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, captures, firstMatch, matches, regexI)
import Dfreview.Spec.Criteria (Draft (..), blockDrafts)
import Dfreview.Spec.Reference (compareNumbers, numKey)
import Dfreview.Spec.Sections (Section (..), SectionStyle (..), acceptanceBlocks)

-- | The proposal-wide criteria this milestone is judged by, and the ones it is not.
data Scoped = Scoped
  { scopedJudged :: [Draft]
  -- ^ Items this milestone is judged by: those that name it, then those
  -- for every milestone, then those for the whole grant.
  , scopedNotJudged :: [Text]
  -- ^ Items that apply to another milestone, or to the whole grant when
  -- this is not the last milestone. They get no verdict here.
  , scopedDropped :: Int
  -- ^ Sentences about how the Fund decides, which are not criteria.
  }
  deriving stock (Eq, Show)

-- | The wide acceptance items that belong to the milestone @number@, given the
-- proposal's milestone sections.
scope :: Text -> [Section] -> Text -> Scoped
scope text sections number =
  Scoped
    { scopedJudged = concat [[d | (d, place) <- classified, place == wanted] | wanted <- [Named, Every, Grant]]
    , scopedNotJudged = [draftText d | (d, NotJudged) <- classified]
    , scopedDropped = length [() | (_, Dropped) <- classified]
    }
  where
    classified =
      [ (d, classify d)
      | block <- acceptanceBlocks text sections
      , d <- blockDrafts text block
      ]
    numbers = nub (sortBy compareNumbers (map sectionNumber (filter (not . rowInside) sections)))
    lastNumber = listToMaybe (reverse numbers)
    oneMilestone = length numbers <= 1
    rowInside s =
      sectionStyle s == TableRow
        && any
          ( \h ->
              sectionStyle h == HeadingSection
                && sectionStart h < sectionStart s
                && sectionStart s <= sectionEnd h
                && numKey (sectionNumber h) /= numKey (sectionNumber s)
          )
          sections

    classify d
      | isProcess (draftText d) = Dropped
      | oneMilestone = Named
      | numKey number `elem` map numKey named = Named
      | mentionsEvery (draftText d) = Every
      | not (null named) = NotJudged
      | fmap numKey lastNumber == Just (numKey number) = Grant
      | otherwise = NotJudged
      where
        named = scopedMentions numbers (draftText d)

-- | How a proposal-wide criterion stands to one milestone.
data Place
  = -- | It names the milestone.
    Named
  | -- | It says it holds for every milestone.
    Every
  | -- | It applies to the whole grant, and this is the last milestone.
    Grant
  | -- | It applies to another milestone, or to the whole grant when this
    -- is not the last milestone.
    NotJudged
  | -- | It says how the Fund decides.
    Dropped
  deriving stock Eq

-- Mentions ---------------------------------------------------------------

-- | The milestones an item names as its scope. An item names a milestone
-- by a range (@from Milestone 2@), by a preposition (@by Milestone 2@), by
-- a leading @Milestone N:@, by a bracketed @(MN)@, or by a phrase like
-- @the Milestone 4 adoption gate@.
scopedMentions :: [Text] -> Text -> [Text]
scopedMentions numbers text = nub (concatMap scopeOf (milestoneMentions text))
  where
    scopeOf (at, end, n)
      | fromPrefix before = fromMilestone numbers n
      | prepPrefix before = [n]
      | atStart before || bracket before after = [n]
      | matches theBefore before && matches ownPart after = [n]
      | otherwise = []
      where
        before = T.toLower (T.take at text)
        after = T.drop end text

    atStart before = T.null (T.strip before) || T.isSuffixOf ":" (T.strip before)
    bracket before after =
      T.isSuffixOf "(" (T.stripEnd before) && T.isPrefixOf ")" (T.stripStart after)

theBefore :: Regex
theBefore = regexI "(?:^|\\s)the\\s+$"

-- | The words that may follow @the Milestone 4@ to name something that
-- belongs to the milestone: its gate, its tranches, its review.
ownPart :: Regex
ownPart =
  regexI
    ( "^(?:['’]s)?\\s+(?:[\\w-]+\\s+){0,2}?(?:gates?|tranches?|payments?|payouts?|acceptance|reviews?|reports?"
        <> "|deliver(?:y|ables?)|submissions?|completion|sign-?off|deadline)\\b"
    )

fromPrefix :: Text -> Bool
fromPrefix =
  matches (regexI "(?:^|[\\s(])(?:from|since|starting\\s+(?:with|from))\\s+$")

prepPrefix :: Text -> Bool
prepPrefix =
  matches (regexI "(?:^|[\\s(,])(?:at|for|in|by|during|within|upon)\\s+$")

fromMilestone :: [Text] -> Text -> [Text]
fromMilestone numbers n = filter (\x -> compareNumbers x n /= LT) numbers

-- | Each milestone a text names, with the place it is named at and where that
-- mention ends.
milestoneMentions :: Text -> [(Int, Int, Text)]
milestoneMentions text =
  [ (at, at + T.length matched, numKey n)
  | (at, matched) <- occurrences mentionRegex text
  , Just [n] <- [captures mentionRegex matched]
  ]

mentionRegex :: Regex
mentionRegex =
  regexI
    ( "\\b(?:(?:mileston(?:e)?s?|phase|stage|tranche)\\s*#?\\s*|m(?=\\d)\\s*#?\\s*)"
        <> "([A-LN-Z]?\\d+(?:\\.\\d+)?[a-z]?)"
    )

-- | Whether the item says it holds for every milestone. @all milestones@ after
-- @upon completion of@ names the end of the grant, not each milestone.
mentionsEvery :: Text -> Bool
mentionsEvery text =
  any notAfterCompletion (occurrences everyRegex lowered)
  where
    lowered = T.toLower text
    notAfterCompletion (at, _) =
      not
        ( "upon completion of"
            `T.isInfixOf` T.take 40 (T.drop (max 0 (at - 40)) lowered)
        )

everyRegex :: Regex
everyRegex =
  regexI "\\b(?:each|every|all|per)\\s+(?:of\\s+)?(?:the\\s+)?(?:[a-z]+\\s+)?milestones?\\b"

-- | The matches of a pattern in a text, with the offset each starts at.
occurrences :: Regex -> Text -> [(Int, Text)]
occurrences r text = go 0 text
  where
    go offset s =
      case firstMatch r s of
        Nothing -> []
        Just matched ->
          let (before, after) = T.breakOn matched s
              at = offset + T.length before
           in (at, matched) : go (at + T.length matched) (T.drop (T.length matched) after)

-- | Whether a sentence only says how the Fund decides, and names no work.
isProcess :: Text -> Bool
isProcess text =
  not (matches workRegex t)
    && ( matches deciderActsRegex t
           || (matches decidedRegex t && matches deciderWordRegex t)
           || matches acceptanceIsRegex t
           || matches paymentIsRegex t
       )
  where
    t = T.strip text

workRegex :: Regex
workRegex =
  regexI
    ( "\\b(?:publish\\w*|deliver\\w*|implement\\w*|merg\\w*|deploy\\w*|document\\w*|tests?|tested"
        <> "|open[- ]source\\w*|provid\\w*|complet\\w*|ship\\w*|build\\w*|built|demo\\w*|integrat\\w*"
        <> "|code|sdk|library|repositor\\w*|api|licen[cs]\\w*|release[sd]?\\s+(?:on|to|as|under|in)\\b)"
    )

deciderActsRegex :: Regex
deciderActsRegex =
  regexI
    ( "\\b(?:committee|foundation|reviewers?|voters?|fund)\\b[^.]{0,80}"
        <> "\\b(?:accepts?|approves?|reviews?|evaluates?|assesses?|judges?|decides?|votes?)\\b"
    )

decidedRegex :: Regex
decidedRegex =
  regexI
    ( "^\\s*(?:(?:each|every|all|the|this|a)\\s+)?(?:(?:milestones?|tranches?|payments?|funds?|deliverables?)"
        <> "\\s+(?:is|are|will\\s+be|shall\\s+be|gets?|got)\\s+"
        <> "(?:accepted|approved|reviewed|evaluated|assessed|voted\\s+on|paid|released|disbursed))\\b"
    )

deciderWordRegex :: Regex
deciderWordRegex = regexI "\\b(?:committee|foundation|reviewers?|voters?|fund)\\b"

paymentIsRegex :: Regex
paymentIsRegex =
  regexI "^\\s*(?:payments?|funds?)\\s+(?:is|are|will\\s+be)\\s+(?:released|paid|disbursed)\\b"

acceptanceIsRegex :: Regex
acceptanceIsRegex =
  regexI
    ( "^\\s*acceptance\\s+(?:of\\s+[^.]{1,60}?\\s+)?"
        <> "(?:depends|rests|is\\s+(?:decided|determined|granted|given|based)"
        <> "|will\\s+be\\s+(?:decided|determined|granted|given|based))\\b"
    )
