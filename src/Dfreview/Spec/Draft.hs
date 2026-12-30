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
  , shown
  , stated
  , proseDrafts
  , append
  , wrap
  , finish
  , points
  , draftLines
  , kept
  , names
  , numbered
  , firstOver
  , ranges
  , joinRanges
  ) where

import Data.Char (isAlpha)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Dfreview.Markdown qualified as Md
import Dfreview.Spec.Labels (isField)
import Dfreview.Spec.Reference (norm)
import Dfreview.Spec.Sentences (sentencesAt)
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
    over = any ((> maxCriterion) . T.length) [trimmed, text]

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
proseDrafts kind parts = go firstLine starts (sentencesAt whole)
  where
    -- the lines are read as one paragraph, so that emphasis, a link or
    -- code that runs over a line end is read as GitHub reads it
    (whole, marks) = Md.seenWithLines (T.intercalate "\n" [T.strip raw | (_, raw) <- parts])
    numbers = V.fromList (map fst parts)
    -- the place in what a reader sees at which each piece starts, with its line
    starts = [(place, fromMaybe firstLine (numbers V.!? (k - 1))) | (place, k) <- marks]
    firstLine = maybe 0 fst (listToMaybe parts)

    -- Each sentence with the lines it starts and ends on. The arguments
    -- are the line reached, the pieces still ahead, and the sentences
    -- still to place.
    go :: Int -> [(Int, Int)] -> [(Int, Text)] -> [Draft]
    go _ _ [] = []
    go line ahead ((at, s) : more) =
      let (passed, later) = span ((<= at) . fst) ahead
          first = foldl' (\_ (_, n) -> n) line passed
          final = foldl' (\_ (_, n) -> n) first (takeWhile ((< at + T.length s) . fst) later)
       in (stated kind s first){draftEnd = final} : go first later more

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
finish d@Draft{draftParts = written}
  | draftOver d || null written = d{draftParts = []}
  | otherwise = d{draftText = T.take maxCriterion joined, draftParts = parts}
  where
    joined = T.concat [partJoin part <> partText part | part <- reverse parts]
    parts = map whole written
    whole part = if partWrapped part then part{partText = shown (partRaw part)} else part

-- | What a reader sees of each paragraph of a finished draft, in order. An
-- item nested under it is one too.
points :: Draft -> [Text]
points d = case draftParts d of
  [] -> [draftText d]
  parts -> map partText (reverse parts)

-- | Every line that some drafts take.
draftLines :: [Draft] -> Set Int
draftLines drafts = Set.fromList [n | d <- drafts, n <- [draftLine d .. draftEnd d]]

-- | The drafts that are criteria: one that names nothing, or one that only
-- says the milestone's title again, is left out.
kept :: Maybe Text -> [Draft] -> [Draft]
kept title = filter (criterion . draftText)
  where
    wanted = maybe "" norm title
    criterion text = names text && (T.null wanted || norm text /= wanted)

-- | Whether a text names something, in however few words (@Vaults@). A text
-- without a word of three letters does not (@1.@, @N/A@), nor do a word for
-- nothing and the name of a milestone's field (@Estimated Delivery@).
names :: Text -> Bool
names text = any named (T.split (not . isAlpha) (T.toLower text)) && not (isField text)
  where
    named word = T.length word >= 3 && word `notElem` wordsForNothing

-- | The words that stand in an item's place where there is none, or none yet.
wordsForNothing :: [Text]
wordsForNothing = ["none", "tba", "tbc", "tbd", "todo"]

-- | The criteria of some drafts: deliverables @D1@, @D2@, ... first, then
-- acceptance criteria. The acceptance criteria are numbered on from the
-- given count, so that those of two lists do not share a number.
numbered :: Maybe Text -> Int -> [Draft] -> [Criterion]
numbered title acceptanceFrom drafts = ofKind Deliverable "D" 0 <> ofKind Acceptance "A" acceptanceFrom
  where
    keep = kept title drafts
    ofKind kind prefix from = zipWith (make prefix) [from + 1 ..] (filter ((== kind) . draftKind) keep)
    make prefix i d =
      Criterion
        { criterionId = prefix <> T.pack (show (i :: Int))
        , criterionKind = draftKind d
        , criterionText = draftText d
        , criterionRaw = Just (draftRaw d)
        , criterionLine = draftLine d
        }

-- | The first draft, by its line, that runs past 'maxCriterion'.
firstOver :: [Draft] -> Maybe Draft
firstOver = listToMaybe . sortOn draftLine . filter draftOver

-- | The lines some drafts take, as ranges in line order. Ranges that touch
-- are joined.
ranges :: [Draft] -> [(Int, Int)]
ranges drafts = joinRanges [(draftLine d, draftEnd d) | d <- drafts]

-- | Some ranges of lines in line order, with those that touch joined.
joinRanges :: [(Int, Int)] -> [(Int, Int)]
joinRanges = reverse . foldl' joinUp [] . sortOn fst
  where
    joinUp done (from, to) = case done of
      (start, end) : before | from <= end + 1 -> (start, max end to) : before
      _ -> (from, to) : done
