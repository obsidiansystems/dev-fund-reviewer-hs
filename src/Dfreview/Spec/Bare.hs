-- | The criteria of a section that has no labelled list. Its top-level
-- list items are the deliverables, and a list item that starts with an
-- "Acceptance" label is an acceptance criterion, mostly one nested under a
-- deliverable:
--
-- > - A client library for the ledger.
-- >   - *Acceptance:* the library passes the conformance suite.
module Dfreview.Spec.Bare
  ( bareBullets
  , labelUnderItem
  ) where

import Control.Applicative ((<|>))
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, firstMatch, matches, regexI, replaceAll)
import Dfreview.Spec.Draft (Draft (..), append, draft, finish, wrap)
import Dfreview.Spec.Labels (Label (..), closes, isLabel, kindOf, labelOf)
import Dfreview.Spec.Page (Item (..), Line (..), leadOf)
import Dfreview.Spec.Walk (Source)
import Dfreview.Types.Milestone (CriterionKind (..))

-- | What is open while the lines are read. Drafts are kept by number,
-- since a later line can add to them.
data Bare = Bare
  { bareDrafts :: IntMap Draft
  , bareInside :: Bool
  -- ^ Whether the lines being read are under a heading that can hold
  -- criteria.
  , bareItem :: Maybe Int
  -- ^ The deliverable being read.
  , bareAccept :: Maybe (Int, Int)
  -- ^ The acceptance criterion under it, and how far in its item stands.
  , bareLast :: Maybe Int
  -- ^ The draft that a line with no blank line before it wraps onto.
  , bareOpen :: [(Int, Int)]
  -- ^ The drafts that a paragraph after a blank line can be part of, each
  -- with the column of its text, the deliverable first.
  }

-- | The criteria of the list items between two lines, both included. The
-- last argument says whether the lines are a milestone's own section: then
-- every heading but a closing one keeps the reader inside. In an issue
-- body, only a heading that names a milestone does.
--
-- Each item takes the lines it wraps onto and the items nested under it.
-- A heading, a rule, a table and a label on a line of its own end the
-- list.
bareBullets :: Source -> Int -> Int -> Bool -> [Draft]
bareBullets source from to underMilestone = map finish (IntMap.elems (bareDrafts (foldl' (step source underMilestone) start [from .. to])))
  where
    start = Bare{bareDrafts = IntMap.empty, bareInside = underMilestone, bareItem = Nothing, bareAccept = Nothing, bareLast = Nothing, bareOpen = []}

ended :: Bare -> Bare
ended b = b{bareItem = Nothing, bareAccept = Nothing, bareLast = Nothing, bareOpen = []}

step :: Source -> Bool -> Bare -> Int -> Bare
step source underMilestone b n = case source n of
  (raw, Heading heading) ->
    ended b{bareInside = if underMilestone then not (closes (Md.headingText heading)) else matches namesMilestone raw}
  _ | not (bareInside b) -> b
  (_, Blank) -> b{bareLast = Nothing}
  (_, Rule) -> ended b
  (_, TableHead _) -> ended b
  (_, TableRest) -> ended b
  (raw, Words) -> wordsLine n raw b
  (_, Bullet item) -> bulletLine n item b

wordsLine :: Int -> Text -> Bare -> Bare
wordsLine n raw b
  | maybe False isLabel (labelOf False raw) = ended b
  | Just i <- bareLast b = change i (\d -> wrap (joinOr " " d) t n d) b
  -- after a blank line: the deepest open item whose text the paragraph is indented to
  | (i, _) : _ <- reverse (filter ((leadOf raw >=) . snd) (bareOpen b)) =
      (change i (\d -> append (joinOr (afterColon d) d) t n d) b){bareLast = Just i}
  -- less indented, it ends the list for the paragraphs after it
  | otherwise = b{bareOpen = [], bareLast = Nothing}
  where
    t = T.strip raw

bulletLine :: Int -> Item -> Bare -> Bare
bulletLine n item b
  | Just rest <- acceptanceText content = acceptanceLine rest
  -- "* **Payment:** ..." is no deliverable, and what is nested under it is no part of the one before
  | itemIndent item == 0, maybe False (closes . labelName) (labelOf True content) = ended b
  | itemIndent item == 0 = deliverableLine
  | otherwise = nestedLine
  where
    content = itemContent item
    acceptanceLine rest =
      let (i, made) = new (draft Acceptance rest n) b
       in made
            { bareAccept = Just (i, itemIndent item)
            , bareLast = Just i
            , bareOpen = filter ((== bareItem b) . Just . fst) (bareOpen b) <> [(i, itemColumn item)]
            }
    deliverableLine =
      let (i, made) = new (draft Deliverable content n) (ended b)
       in made{bareItem = Just i, bareLast = Just i, bareOpen = [(i, itemColumn item)]}
    -- nested under the acceptance criterion when it stands further in than that one, else under the deliverable
    nestedLine =
      let underAccept = case bareAccept b of
            Just (i, indent) | itemIndent item > indent -> Just i
            _ -> Nothing
          under = underAccept <|> bareItem b
          kept
            | isJust underAccept = b
            | otherwise = b{bareAccept = Nothing, bareOpen = filter ((/= fmap fst (bareAccept b)) . Just . fst) (bareOpen b)}
          added i = change i (\d -> append (joinOr (afterColon d) d) (T.strip content) n d) kept
       in (maybe kept added under){bareLast = under}

-- | The join before a nested item or a paragraph: none when the draft has
-- no text of its own yet, as an acceptance label with nothing after it.
joinOr :: Text -> Draft -> Text
joinOr join d = if T.null (draftText d) then "" else join

afterColon :: Draft -> Text
afterColon d = if ":" `T.isSuffixOf` draftText d then " " else "; "

new :: Draft -> Bare -> (Int, Bare)
new d b = (i, b{bareDrafts = IntMap.insert i d (bareDrafts b)})
  where
    i = maybe 0 ((+ 1) . fst) (IntMap.lookupMax (bareDrafts b))

change :: Int -> (Draft -> Draft) -> Bare -> Bare
change i f b = b{bareDrafts = IntMap.adjust f i (bareDrafts b)}

-- | The text of a list item after an "Acceptance" label that it starts
-- with: in asterisks (@*Acceptance (Public Good):* ...@), or without them
-- and with its colon (@Acceptance Criteria: ...@).
acceptanceText :: Text -> Maybe Text
acceptanceText content
  | matches starredStart content = Just (replaceAll starredLabel "" content)
  | Just label <- firstMatch plainLabel content = Just (T.drop (T.length label) content)
  | otherwise = Nothing

starredStart :: Regex
starredStart = regexI "\\A\\*{1,2}acceptance"

starredLabel :: Regex
starredLabel = regexI "\\A\\*{1,2}acceptance(?: criteria)?(?: \\([^)]*\\))?:?\\*{1,2}:?\\s*"

plainLabel :: Regex
plainLabel = regexI "\\Aacceptance(?: criteria)?(?: \\([^)]*\\))?:\\s*"

-- | A heading of an issue body that names a milestone.
namesMilestone :: Regex
namesMilestone = regexI "milestone|\\bm\\d"

-- | Whether a section's list has no label of its own although a criteria
-- label stands in it: the first such label is on an item nested under a
-- top-level item, which 'bareBullets' takes for a deliverable. Reading by
-- labels would then find nothing before it. A heading that is a criteria
-- label, or a table, before it keeps the reading by labels.
labelUnderItem :: Source -> Int -> Int -> Bool
labelUnderItem source from to = go from False
  where
    go n item
      | n > to = False
      | otherwise = case source n of
          (_, Blank) -> go (n + 1) item
          (_, TableHead _) -> False
          (_, Heading heading)
            | isJust (kindOf (Md.headingText heading)) -> False
            | otherwise -> go (n + 1) False
          (_, Rule) -> go (n + 1) False
          (_, TableRest) -> go (n + 1) False
          (_, Bullet bullet) -> case labelOf True (itemContent bullet) of
            Just label | isJust (kindOf (labelName label)) -> itemIndent bullet > 0 && item
            found
              | itemIndent bullet == 0 -> go (n + 1) (not (maybe False (closes . labelName) found))
              | otherwise -> go (n + 1) item
          (raw, Words) -> case labelOf False raw of
            Just label
              | isJust (kindOf (labelName label)) -> False
              | labelColon label || closes (labelName label) -> go (n + 1) False
            _ -> go (n + 1) item
