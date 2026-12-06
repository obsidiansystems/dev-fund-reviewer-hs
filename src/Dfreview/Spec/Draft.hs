-- | A criterion while it is being read: its text, the lines it takes, and
-- the lines that are added to it as the reader goes on.
--
-- A list item takes in the lines it wraps onto, the items nested under it
-- and the paragraphs indented under it. No criterion grows past
-- 'maxCriterion' characters: one that would is marked ('draftOver'), and
-- a milestone with such a criterion is given no criteria at all, since
-- judging a part of a promise could pass the milestone on that part.
module Dfreview.Spec.Draft
  ( Draft (..)
  , maxCriterion
  , draft
  , stated
  , proseDrafts
  , append
  , wrap
  , finish
  , kept
  , numbered
  , firstOver
  , ranges
  ) where

import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Dfreview.Markdown qualified as Md
import Dfreview.Spec.Reference (norm)
import Dfreview.Spec.Sentences (sentences)
import Dfreview.Types.Milestone (Criterion (..), CriterionKind (..))

-- | One criterion before it is numbered.
data Draft = Draft
  { draftKind :: CriterionKind
  , draftText :: Text
  -- ^ What a reader sees of it.
  , draftRaw :: Text
  -- ^ Its Markdown as written. For a sentence cut from prose, the same as
  -- 'draftText'.
  , draftLine :: Int
  -- ^ The line it starts on.
  , draftEnd :: Int
  -- ^ The last line it takes: its wrapped lines and what is nested under it.
  , draftProse :: Bool
  -- ^ Whether it is a sentence of a paragraph. A list under the same label
  -- wins over such sentences.
  , draftOver :: Bool
  -- ^ Whether it runs past 'maxCriterion', so that what it holds stops
  -- short of its end.
  , draftParts :: [Part]
  -- ^ Its paragraphs once a line is added to it, the last one first.
  }
  deriving stock (Eq, Show)

-- | One paragraph of a draft: what joins it to the one before, its
-- Markdown, and what a reader sees of it.
data Part = Part
  { partJoin :: Text
  , partRaw :: Text
  , partText :: Text
  , partWrapped :: Bool
  -- ^ Whether a wrapped line went on with it. Then 'finish' reads the
  -- paragraph whole, so that emphasis across its lines is read as GitHub
  -- reads it.
  }
  deriving stock (Eq, Show)

-- | The most characters the bot reads of one criterion, of its text and of
-- its Markdown each. It is over four times the longest criterion of the
-- Fund's proposals.
maxCriterion :: Int
maxCriterion = 8000

-- | A line of Markdown as a criterion.
draft :: CriterionKind -> Text -> Int -> Draft
draft kind raw line = (stated kind text line){draftRaw = T.take maxCriterion trimmed, draftOver = over}
  where
    trimmed = T.strip raw
    text = shown raw
    over = T.length trimmed > maxCriterion || T.length text > maxCriterion

-- | What a reader sees of a piece of Markdown.
shown :: Text -> Text
shown = Md.seenText . Md.seen

-- | A criterion from text that is already what a reader sees.
stated :: CriterionKind -> Text -> Int -> Draft
stated kind text line =
  Draft
    { draftKind = kind
    , draftText = T.take maxCriterion text
    , draftRaw = T.take maxCriterion text
    , draftLine = line
    , draftEnd = line
    , draftProse = False
    , draftOver = T.length text > maxCriterion
    , draftParts = []
    }

-- | One draft for each sentence of some consecutive lines, which are read
-- as one paragraph. Each line is given with its number. A sentence that
-- ends in a colon stays, since it can hold a count.
proseDrafts :: CriterionKind -> [(Int, Text)] -> [Draft]
proseDrafts kind parts = go (Md.seenText whole) firstLine 0 starts (sentences whole)
  where
    -- the lines are read as one paragraph, so that emphasis, a link or
    -- code that runs over a line end is read as GitHub reads it
    (whole, marks) = Md.seenWithLines (T.intercalate "\n" [T.strip raw | (_, raw) <- parts])
    numbers = V.fromList (map fst parts)
    -- the place in what a reader sees at which each piece starts, with its line
    starts = [(place, fromMaybe firstLine (numbers V.!? (k - 1))) | (place, k) <- marks]
    firstLine = case parts of
      (line, _) : _ -> line
      [] -> 0

    -- Each sentence with the lines it starts and ends on. The arguments
    -- are the rest of the paragraph, the line and the place reached, the
    -- line starts still ahead, and the sentences still to place.
    go :: Text -> Int -> Int -> [(Int, Int)] -> [Text] -> [Draft]
    go _ _ _ _ [] = []
    go rest line place ahead (s : more) =
      let (before, found) = T.breakOn s rest
          at = place + T.length before
          end = at + T.length s
          (passed, later) = span ((<= at) . fst) ahead
          first = foldl' (\_ (_, n) -> n) line passed
          final = foldl' (\_ (_, n) -> n) first (takeWhile ((< end) . fst) later)
       in (stated kind s first){draftEnd = final} : go (T.drop (T.length s) found) first end later more

-- | Add a nested item or a paragraph to a draft, after the given join.
-- Past 'maxCriterion' nothing is added and the draft is marked.
append :: Text -> Text -> Int -> Draft -> Draft
append = grow False

-- | Add a line that the draft's last paragraph wraps onto, after the given
-- join.
wrap :: Text -> Text -> Int -> Draft -> Draft
wrap = grow True

grow :: Bool -> Text -> Text -> Int -> Draft -> Draft
grow wrapped join raw line d
  | draftOver d = d{draftEnd = line}
  | T.length newText > maxCriterion || T.length newRaw > maxCriterion = d{draftOver = True, draftEnd = line}
  | otherwise = d{draftText = newText, draftRaw = newRaw, draftEnd = line, draftParts = parts}
  where
    text = shown raw
    newText = draftText d <> join <> text
    newRaw = draftRaw d <> join <> raw
    opened = case draftParts d of
      [] -> [Part{partJoin = "", partRaw = draftRaw d, partText = draftText d, partWrapped = False}]
      some -> some
    parts = case opened of
      lastPart : before
        | wrapped -> lastPart{partRaw = partRaw lastPart <> join <> raw, partWrapped = True} : before
      _ -> Part{partJoin = join, partRaw = raw, partText = text, partWrapped = False} : opened

-- | A draft as the reader leaves it: each paragraph that a wrapped line
-- went on with is read whole.
finish :: Draft -> Draft
finish d
  | draftOver d || null (draftParts d) = d{draftParts = []}
  | otherwise = d{draftText = T.take maxCriterion (T.concat (map whole (reverse (draftParts d)))), draftParts = []}
  where
    whole part = partJoin part <> (if partWrapped part then shown (partRaw part) else partText part)

-- | The drafts that are criteria: one shorter than eight characters, or
-- one that only says the milestone's title again, is left out.
kept :: Maybe Text -> [Draft] -> [Draft]
kept title = filter (\d -> T.length (draftText d) >= 8 && (T.null wanted || norm (draftText d) /= wanted))
  where
    wanted = maybe "" norm title

-- | The criteria of some drafts: deliverables @D1@, @D2@, ... first, then
-- acceptance criteria. The acceptance criteria are numbered on from the
-- given count, so that those of two lists do not share a number.
numbered :: Maybe Text -> Int -> [Draft] -> [Criterion]
numbered title acceptanceFrom drafts = ofKind Deliverable "D" 0 <> ofKind Acceptance "A" acceptanceFrom
  where
    keep = kept title drafts
    ofKind kind prefix from = zipWith (make kind prefix) [from + 1 ..] (filter ((== kind) . draftKind) keep)
    make kind prefix i d =
      Criterion
        { criterionId = prefix <> T.pack (show (i :: Int))
        , criterionKind = kind
        , criterionText = draftText d
        , criterionLine = draftLine d
        }

-- | The first draft, by its line, that runs past 'maxCriterion'.
firstOver :: [Draft] -> Maybe Draft
firstOver drafts = case sortOn draftLine (filter draftOver drafts) of
  first : _ -> Just first
  [] -> Nothing

-- | The lines some drafts take, as ranges in line order. Ranges that touch
-- are joined.
ranges :: [Draft] -> [(Int, Int)]
ranges = reverse . foldl' joinUp [] . sortOn draftLine
  where
    joinUp done d = case done of
      (start, end) : before | draftLine d <= end + 1 -> (start, max end (draftEnd d)) : before
      _ -> (draftLine d, draftEnd d) : done
