-- | Reading the criteria of some lines: the items of lists, the text of
-- labels and the cells of tables, each of the kind that the label or the
-- heading over it says.
--
-- The reader goes through the lines once and keeps what is open:
--
-- * the /kind/ of criteria that the last label or heading opened, if any;
-- * the list items and the prose read under it so far. When the part
--   ends, a list wins: its items are the criteria, and prose counts only
--   where there is no list;
-- * the item that the next line can go on with. A line right under an item
--   wraps onto it, an item nested under it is added to it, and so is a
--   paragraph indented to its text after a blank line.
--
-- A criteria label opens a part of its kind. A closing label
-- (@**Payment:**@) or a rule ends the part and opens none. Any other label
-- on a line of its own ends the part too, except right under a criteria
-- label, where it only introduces the list (@We ship these:@). A list item
-- that is a label of work done before the proposal, or of what is out of
-- scope or what the work depends on, is an item of the open part, and the
-- second gives no criterion. It ends the part only when it stands further
-- out than the part's list or, right after a criteria label that is a list
-- item, than the column where that item's text starts.
module Dfreview.Spec.Walk
  ( walk
  , Source
  , sourceOf
  ) where

import Control.Applicative ((<|>))
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Spec.Draft (Draft (..), append, draft, finish, proseDrafts, wrap)
import Dfreview.Spec.Labels (Label (..), closes, isLabel, isOutOfScope, isPrior, kindOf, labelOf)
import Dfreview.Spec.Page (Item (..), Line (..), Page, classify, leadOf, lineAt)
import Dfreview.Spec.Tables (tableDrafts)
import Dfreview.Types.Milestone (CriterionKind (..))

-- | The lines a walk reads: for each line number, the line as written and
-- what it is.
type Source = Int -> (Text, Line)

-- | The lines of a page.
sourceOf :: Page -> Source
sourceOf page n = (lineAt page n, classify page n)

-- | What is open while the lines are read. Drafts that a later line can
-- still add to are kept by number in 'walkDrafts'.
data Walk = Walk
  { walkDrafts :: IntMap Draft
  , walkOut :: [Int]
  -- ^ The drafts that are settled, the newest first.
  , walkMode :: Maybe CriterionKind
  -- ^ The kind of criteria that is open.
  , walkBullets :: [Int]
  -- ^ The list items of the open part, the newest first.
  , walkProse :: [Draft]
  -- ^ The sentences of the open part's paragraphs, the newest first.
  , walkPara :: [(Int, Text)]
  -- ^ The lines of the paragraph being read, the newest first.
  , walkIndent :: Maybe Int
  -- ^ How far in the open list's items stand.
  , walkCont :: Maybe Int
  -- ^ The draft that a line with no blank line before it wraps onto.
  , walkTop :: Maybe (Int, Int)
  -- ^ The last item of the open list and the column of its text.
  , walkOwn :: Maybe (Int, Maybe Int)
  -- ^ For a criteria label that is a list item: the column of its text,
  -- and the last draft of the label's own text.
  , walkText :: Maybe (CriterionKind, [(Int, Text)])
  -- ^ A label's text with the lines it wraps onto, the newest first.
  }

-- | The criteria between two lines, both included. The base kind is that
-- of an item under no criteria label: none in a milestone's section,
-- acceptance in the proposal-wide section, and a deliverable for the lists
-- under other titles in a section that names no deliverable. A skipped line
-- gives no item, though a list item there still makes a list, and words
-- there are still prose of the open part.
walk :: Source -> Int -> Int -> Maybe CriterionKind -> Set Int -> [Draft]
walk source from to base skip = settled (go from start)
  where
    start =
      Walk
        { walkDrafts = IntMap.empty
        , walkOut = []
        , walkMode = base
        , walkBullets = []
        , walkProse = []
        , walkPara = []
        , walkIndent = Nothing
        , walkCont = Nothing
        , walkTop = Nothing
        , walkOwn = Nothing
        , walkText = Nothing
        }
    settled w = filter (not . leftOut) (map finish (reverse (mapMaybe (`IntMap.lookup` walkDrafts w) (walkOut w))))
    -- an item of what is out of scope is left out with all that is nested under it
    leftOut d = maybe False (isOutOfScope . labelName) (labelOf True (draftRaw d))

    go n w
      | n > to = endBlock w
      | Set.member n skip = go (n + 1) (skipped n (snd (source n)) w)
      | otherwise = case source n of
          (_, TableHead table) ->
            let cells = [d | d <- tableDrafts table Nothing, not (Set.member (draftLine d) skip)]
                after = foldl' (flip settle) ((endBlock w){walkMode = base}) cells
             in go (foldl' max n (map Md.rowLine (Md.tableRows table)) + 1) after
          (_, Blank) -> go (n + 1) ((endPara (endText w)){walkCont = Nothing})
          (_, Heading heading) ->
            let name = Md.headingText heading
                mode = kindOf name <|> if closes name then Nothing else base
             in go (n + 1) ((endBlock w){walkMode = mode})
          (_, Rule) -> go (n + 1) ((endBlock w){walkMode = Nothing})
          (_, TableRest) -> go (n + 1) ((endBlock w){walkMode = Nothing})
          (raw, Bullet item) -> go (n + 1) (line n raw (Just item) w)
          (raw, Words) -> go (n + 1) (line n raw Nothing w)

    line n raw bullet w0 = case labelOf (isJust bullet) (maybe raw itemContent bullet) of
      Just label | isLabel label -> labelled n raw bullet label (endText w0)
      _ -> plainLine n raw bullet w0

    labelled n raw bullet label w
      | Just kind <- kindOf name =
          (endBlock w)
            { walkMode = Just kind
            , walkText = if T.null (T.strip rest) then Nothing else Just (kind, [(n, rest)])
            , walkOwn = fmap (\item -> (itemColumn item, Nothing)) bullet
            }
      -- "We ship these:" right under "Deliverables:" introduces the list
      | Nothing <- bullet
      , isJust (walkMode w)
      , T.null rest
      , not (closes name)
      , null (walkBullets w)
      , null (walkProse w)
      , null (walkPara w) =
          w
      -- "- **Already shipped:** ..." and "- **Out of scope:** ..." inside a list are items, as new work can follow them
      | Just item <- bullet
      , isPrior name || isOutOfScope name
      , itemIndent item >= fromMaybe 0 (walkIndent w <|> fmap fst (walkOwn w)) =
          plainLine n raw bullet w
      -- "- **Payment:**", or a bold line that is no list item, ends the list
      | closes name || isNothing bullet =
          let mode = if closes name then Nothing else base
              ended = (endBlock w){walkMode = mode}
           in case mode of
                -- in the proposal-wide section "**Code Quality:** All code ..." is an item
                Just kind
                  | not (T.null rest) ->
                      let (i, made) = new (draft kind (T.strip raw) n) ended
                       in made{walkBullets = i : walkBullets made, walkCont = Just i}
                _ -> ended
      -- "- **Public API v1:** REST endpoints" inside a list is an item
      | otherwise = plainLine n raw bullet w
      where
        name = labelName label
        rest = labelRest label

-- | A skipped line: an empty draft for a list item or a line of words, which
-- numbering leaves out, so that a title after it ends the part.
skipped :: Int -> Line -> Walk -> Walk
skipped n what w0 = open{walkCont = Nothing}
  where
    w = endText w0
    blank kind = draft kind "" n
    open = case (walkMode w, what) of
      (Just kind, Bullet _) -> push (blank kind) (endPara w)
      (Just kind, Words) -> w{walkProse = blank kind : walkProse w}
      _ -> w

plainLine :: Int -> Text -> Maybe Item -> Walk -> Walk
plainLine n raw bullet w = case (walkMode w, bullet) of
  (Nothing, _) -> w
  (Just kind, Nothing) -> wordsLine kind n raw w
  (Just kind, Just item) -> bulletLine kind n item (endPara (endText w))

-- | A line that is no list item: a label's text and a wrapped item go on.
wordsLine :: CriterionKind -> Int -> Text -> Walk -> Walk
wordsLine kind n raw w
  | Just (textKind, parts) <- walkText w = w{walkText = Just (textKind, (n, raw) : parts)}
  | Just i <- walkCont w = change i (wrap " " t n) w
  | Just (i, column) <- walkTop w, lead >= column = paragraph i w
  | Just (column, target) <- walkOwn w
  , not (null (walkBullets w))
  , lead >= column = case target of
      Just i -> paragraph i w
      Nothing ->
        let (i, made) = new (draft kind t n) w
         in made{walkOut = i : walkOut made, walkOwn = Just (column, Just i), walkCont = Just i}
  | otherwise = w{walkPara = (n, raw) : walkPara w, walkTop = Nothing, walkOwn = Nothing}
  where
    t = T.strip raw
    lead = leadOf raw
    -- a paragraph after a blank line is part of the item it is indented to
    paragraph i state = (change i (\d -> append (joinAfter d) t n d) state){walkCont = Just i}

bulletLine :: CriterionKind -> Int -> Item -> Walk -> Walk
bulletLine kind n item w = case (walkBullets w, walkIndent w) of
  -- an item nested under another is detail of the one above it
  (lastItem : _, Just indent)
    | itemIndent item > indent ->
        (change lastItem (\d -> append (joinAfter d) (T.strip (itemContent item)) n d) w){walkCont = Just lastItem}
  _ ->
    let (i, made) = new (draft kind (itemContent item) n) w
     in made
          { walkBullets = i : walkBullets made
          , walkCont = Just i
          , walkTop = Just (i, itemColumn item)
          , walkIndent = Just (maybe (itemIndent item) (min (itemIndent item)) (walkIndent w))
          }

-- | What joins a nested item or a paragraph to a draft: the first one
-- after a colon goes on with its sentence.
joinAfter :: Draft -> Text
joinAfter d = if ":" `T.isSuffixOf` draftText d then " " else "; "

new :: Draft -> Walk -> (Int, Walk)
new d w = (i, w{walkDrafts = IntMap.insert i d (walkDrafts w)})
  where
    i = maybe 0 (+ 1) (newest w)

-- | The number of the draft made last.
newest :: Walk -> Maybe Int
newest = fmap fst . IntMap.lookupMax . walkDrafts

change :: Int -> (Draft -> Draft) -> Walk -> Walk
change i f w = w{walkDrafts = IntMap.adjust f i (walkDrafts w)}

-- | A new item of the open list.
push :: Draft -> Walk -> Walk
push d w = let (i, made) = new d w in made{walkBullets = i : walkBullets made}

-- | A draft that is settled.
settle :: Draft -> Walk -> Walk
settle d w = let (i, made) = new d w in made{walkOut = i : walkOut made}

-- | A label's text ends: its sentences are criteria.
endText :: Walk -> Walk
endText w = case walkText w of
  Nothing -> w
  Just (kind, parts) ->
    let made = foldl' (flip settle) w (proseDrafts kind (reverse parts))
        lastMade = if newest made == newest w then Nothing else newest made
     in made{walkText = Nothing, walkOwn = fmap (\(column, _) -> (column, lastMade)) (walkOwn made)}

-- | A paragraph ends: its sentences may be criteria of the open part.
endPara :: Walk -> Walk
endPara w = case (walkMode w, walkPara w) of
  (Just kind, _ : _) ->
    w{walkProse = reverse [d{draftProse = True} | d <- proseDrafts kind (reverse (walkPara w))] <> walkProse w, walkPara = []}
  _ -> w{walkPara = []}

-- | The open part ends. A list under a label is its items, and prose
-- under the label counts only when there is no list.
endBlock :: Walk -> Walk
endBlock w0 = closed{walkBullets = [], walkProse = [], walkIndent = Nothing, walkCont = Nothing, walkTop = Nothing, walkOwn = Nothing}
  where
    w = endPara (endText w0)
    closed
      | null (walkBullets w) = foldl' (flip settle) w (reverse (walkProse w))
      | otherwise = w{walkOut = walkBullets w <> walkOut w}
