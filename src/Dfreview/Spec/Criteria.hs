-- | The criteria of a milestone's section and of an issue body.
--
-- A section is read by its labels ("Dfreview.Spec.Walk"). Where that gives
-- nothing, its list is read as a plain list of deliverables
-- ("Dfreview.Spec.Bare"). Where it gives acceptance criteria and no
-- deliverable, the lists under other titles are the deliverables
-- ('withTitled'). A section that is a row of a table gives the criteria of
-- the row's cells ("Dfreview.Spec.Tables"). The paragraphs that give none
-- are read apart ('outsideLists').
module Dfreview.Spec.Criteria
  ( sectionDrafts
  , bodyDrafts
  , outsideLists
  ) where

import Data.Char (isAlphaNum)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Spec.Bare (bareBullets, labelUnderItem)
import Dfreview.Spec.Draft (Draft (..), draftLines, shown)
import Dfreview.Spec.Labels (Label (..), closes, closing, isLabel, labelOf)
import Dfreview.Spec.Page (Item (..), Line (..), Page (..), classify, leadOf, lineAt, lineCount)
import Dfreview.Spec.Sections (Layout (..), Section (..), SectionStyle (..), within)
import Dfreview.Spec.Tables (tableDrafts)
import Dfreview.Spec.Walk (Source, sourceOf, walk)
import Dfreview.Types.Milestone (CriterionKind (..))

-- | The criteria of a section. Under the proposal-wide acceptance heading
-- every one is an acceptance criterion.
sectionDrafts :: Page -> Layout -> Section -> [Draft]
sectionDrafts page layout section
  | accept = [d{draftKind = Acceptance} | d <- drafts]
  | otherwise = drafts
  where
    start = sectionStart section
    accept = any (`within` start) (layoutWide layout)
    written = sourceOf page
    source = case (sectionStyle section, classify page start) of
      (ListItem, Bullet item) -> outdented (itemColumn item) written
      _ -> written
    from = start + 1
    to = sectionEnd section
    drafts = case sectionStyle section of
      TableRow -> case Map.lookup start (pageTableLines page) of
        Just table -> tableDrafts table (Just start)
        Nothing -> []
      -- a list whose first criteria label is nested under an item is read as a plain list
      _
        | null walked -> bareBullets source from to True
        | otherwise -> withTitled page (from, to) walked
    walked
      | not accept && labelUnderItem source from to = []
      | otherwise = walk source from to (if accept then Just Acceptance else Nothing) Set.empty

-- | The lines nested under a list item as they would stand outside of it.
-- The number is how many characters stand before the item's own text.
outdented :: Int -> Source -> Source
outdented column source n = (T.drop (min column (leadOf raw)) raw, inner)
  where
    (raw, line) = source n
    inner = case line of
      Bullet item -> Bullet item{itemIndent = moved (itemIndent item), itemColumn = moved (itemColumn item)}
      _ -> line
    moved place = max 0 (place - column)

-- | The criteria an issue body lists: those of the whole body, read as one
-- section. A list under another title is left out there, since the body may
-- be the delivery report, with its evidence and the steps to check it.
bodyDrafts :: Page -> [Draft]
bodyDrafts page = if null walked then bareBullets source 1 to False else walked
  where
    source = sourceOf page
    to = lineCount page
    walked
      | labelUnderItem source 1 to = []
      | otherwise = walk source 1 to Nothing Set.empty

-- | The criteria that the labels between two lines gave. Where they name no
-- deliverable, the items of the lists under other titles come first, as
-- the deliverables:
--
-- > **Contracts Library:**
-- >
-- > - Modular Hooks
-- >
-- > **Acceptance Criteria:**
-- >
-- > - The library passes its tests.
--
-- A list before the first title is none of them. Right under a
-- milestone's heading it holds the milestone's own parts, as
-- @- **Scope:** ...@. Neither is a list under a heading of amounts, risks
-- or the like.
withTitled :: Page -> (Int, Int) -> [Draft] -> [Draft]
withTitled page (from, to) labelled
  | any delivered labelled = labelled
  | otherwise = titled <> labelled
  where
    source = sourceOf page
    titled = case filter title [from .. to] of
      first : _ -> filter listed (walk source first to (Just Deliverable) (draftLines labelled))
      [] -> []
    listed d@Draft{draftLine = line} = delivered d && item line && not (underClosingHeading page from line)
    delivered = (== Deliverable) . draftKind
    title n = case source n of
      (_, Heading _) -> True
      -- the list after a table does not stand right under the milestone's heading
      (_, TableHead _) -> True
      (raw, Words) -> isTitle raw
      _ -> False
    item n = case source n of
      (_, Bullet _) -> True
      _ -> False

-- | Whether a line is a label, or bold words alone with no colon.
isTitle :: Text -> Bool
isTitle line = maybe False (\label -> isLabel label || T.null (labelRest label)) (labelOf False line)

-- | The paragraphs between two lines that gave no criterion, as a reader
-- sees them, each with its first line. The set holds the lines that did
-- give one.
--
-- A paragraph starts at the left margin, since an indented one is part of
-- a list item, and it ends before a label. A title in bold and words that
-- lead into a list (@The committee decides by these, in order:@) are none,
-- and neither is the text under a heading of dates, amounts or the like, or
-- a paragraph right under a label of that kind.
outsideLists :: Page -> Set Int -> (Int, Int) -> [(Int, Text)]
outsideLists page criteria (from, to) =
  [ (first, text)
  | block@(first : _) <- blocks [from .. to]
  , leadOf (lineAt page first) == 0
  , not (underClosing first)
  , let text = shown (T.intercalate "\n" (map (lineAt page) (takeWhile plainWords block)))
  , T.any isAlphaNum text
  , not (":" `T.isSuffixOf` text)
  ]
  where
    -- a list item and the lines it wraps onto stay in one block
    blocks ns = case break divides (dropWhile divides ns) of
      ([], _) -> []
      (block, rest) -> block : blocks rest
    divides n = case classify page n of
      Words -> False
      Bullet _ -> False
      _ -> True
    plainWords n = case classify page n of
      Words -> Set.notMember n criteria && not (isTitle (lineAt page n))
      _ -> False
    underClosing n = underClosingHeading page from n || underLabel
      where
        -- a closing label alone on its line, with a blank line under it
        underLabel = case dropWhile (T.null . T.strip . lineAt page) [n - 1, n - 2 .. from] of
          above : _ -> maybe False (\label -> T.null (labelRest label) && closing label) (labelOf False (lineAt page above))
          [] -> False

-- | Whether the nearest heading over a line is one of dates, amounts,
-- risks or the like. A heading before the first given line counts for
-- none.
underClosingHeading :: Page -> Int -> Int -> Bool
underClosingHeading page from n = case Map.lookupLT n (pageHeadings page) of
  Just (line, heading) -> line >= from && closes (Md.headingText heading)
  Nothing -> False
