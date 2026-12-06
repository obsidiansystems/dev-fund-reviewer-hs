-- | The criteria of a milestone's section, of an issue body, and of the
-- proposal-wide acceptance section.
--
-- A section is read by its labels ("Dfreview.Spec.Walk"). Where that gives
-- nothing, its list is read as a plain list of deliverables
-- ("Dfreview.Spec.Bare"). A section that is a row of a table gives the
-- criteria of the row's cells ("Dfreview.Spec.Tables").
module Dfreview.Spec.Criteria
  ( sectionDrafts
  , bodyDrafts
  , Entry (..)
  , wideEntries
  , wideRest
  ) where

import Data.List (find, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, captures, matches, regex)
import Dfreview.Spec.Bare (bareBullets, labelUnderItem)
import Dfreview.Spec.Draft (Draft (..))
import Dfreview.Spec.Labels (Label (..), labelOf)
import Dfreview.Spec.Page (Item (..), Line (..), Page (..), leadOf, lineCount)
import Dfreview.Spec.Sections (Block (..), Layout (..), Section (..), SectionStyle (..), refOf, within)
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
    accept = any (`within` sectionStart section) (layoutWide layout)
    source = sourceOf page
    from = sectionStart section + 1
    to = sectionEnd section
    drafts = case sectionStyle section of
      TableRow -> maybe [] (\table -> tableDrafts table (Just (sectionStart section))) (Map.lookup (sectionStart section) (pageTableLines page))
      _ ->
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

-- | A part of the proposal-wide acceptance section that is one
-- milestone's own.
data Entry = Entry
  { entryNumber :: Text
  , entryStart :: Int
  , entryEnd :: Int
  , entryDrafts :: [Draft]
  }

-- | The milestones' own entries in a proposal-wide acceptance section:
-- the milestone sections under it (@## Milestone 1: ...@,
-- @**M1 (keys repository):**@), and the list items and labels that start
-- with one milestone (@- **Milestone 2:** ...@, @- Milestone 3 demonstrates ...@).
--
-- The milestone's name is not part of the criterion:
-- @- **Milestone 2:** text@ is read as @- text@, and @- **Milestone 2:**@
-- alone as the list nested under it.
wideEntries :: Page -> Layout -> Block -> [Entry]
wideEntries page layout block = sortOn entryStart (sections <> labelled 0 labels)
  where
    source = sourceOf page
    sections =
      [ Entry{entryNumber = sectionNumber s, entryStart = sectionStart s, entryEnd = min (sectionEnd s) (blockEnd block), entryDrafts = sectionDrafts page layout s}
      | s <- layoutSections layout
      , block `within` sectionStart s
      ]
    covered n = any (\e -> entryStart e <= n && n <= entryEnd e) sections
    labels =
      [ found
      | n <- [blockStart block + 1 .. blockEnd block]
      , not (covered n)
      , Just found <- [entryLabel n (source n)]
      ]
    starts = Set.fromList (map entryStart sections <> [n | (n, _, _, _) <- labels])

    labelled _ [] = []
    labelled reached ((n, indent, number, rest) : more)
      -- a label inside the entry before it is part of that entry
      | n <= reached = labelled reached more
      | otherwise =
          let end = entryEndOf source n (blockEnd block) indent starts
              edited m
                | m == n = case rest of
                    Nothing -> source m
                    Just text
                      | T.null (T.strip text) -> ("", Blank)
                      | otherwise ->
                          let line = T.replicate indent " " <> "- " <> text
                           in (line, Bullet Item{itemIndent = indent, itemColumn = indent + 2, itemContent = text})
                | otherwise = source m
              drafts = [d{draftKind = Acceptance} | d <- walk edited n end (Just Acceptance) Set.empty]
           in Entry{entryNumber = number, entryStart = n, entryEnd = end, entryDrafts = drafts} : labelled end more

-- | A list item or a line that starts with one milestone: its line, how
-- far in it stands, the milestone, and for a bold name the text after it.
entryLabel :: Int -> (Text, Line) -> Maybe (Int, Int, Text, Maybe Text)
entryLabel n (raw, what) = case what of
  Bullet item -> named (itemIndent item) (itemContent item) True
  Words -> named (leadOf raw) (T.strip raw) False
  _ -> Nothing
  where
    named indent body bullet = case captures boldName body of
      Just [name, rest] -> fmap (\number -> (n, indent, number, Just rest)) (refOf (Md.plain name))
      _
        | bullet -> fmap (\number -> (n, indent, number, Nothing)) (refOf (Md.plain (T.take 120 body)))
        | otherwise -> Nothing

-- | Bold words at the start, an optional colon, and the rest.
boldName :: Regex
boldName = regex "\\A\\*\\*([^*]{1,80}?)\\*\\*:?\\s*([\\s\\S]*)\\z"

-- | The last line of the list item or label on a line: the lines it wraps
-- onto and the items nested under it.
entryEndOf :: Source -> Int -> Int -> Int -> Set.Set Int -> Int
entryEndOf source a to indent starts = go (a + 1) a False
  where
    go n end blank
      | n > to = end
      | otherwise = case source n of
          (_, Blank) -> go (n + 1) end True
          _ | Set.member n starts -> end
          (_, Heading _) -> end
          (_, Rule) -> end
          (_, TableHead _) -> end
          (_, TableRest) -> end
          (raw, what)
            | leadOf raw <= indent && (isBullet what || blank || isJust (labelOf (isBullet what) (contentOf raw what))) -> end
            | otherwise -> go (n + 1) n False
    isBullet what = case what of
      Bullet _ -> True
      _ -> False
    contentOf raw what = case what of
      Bullet item -> itemContent item
      _ -> raw

-- | The rest of a proposal-wide acceptance section: the criteria that are
-- no milestone's entry. Each says in its own words for whom it is set, if
-- it says so at all. Where the section has a list or labelled lines, its
-- prose is an introduction and gives no criteria.
wideRest :: Page -> Block -> [Entry] -> [Draft]
wideRest page block entries =
  [ d{draftKind = Acceptance}
  | d <- walk source (blockStart block + 1) (blockEnd block) (Just Acceptance) skip
  , T.length (draftText d) >= 8
  , not (hasList && draftProse d)
  , not (matches labelAlone (draftRaw d))
  ]
  where
    source = sourceOf page
    skip = Set.fromList [n | e <- entries, n <- [entryStart e .. entryEnd e]]
    hasList = isJust (find listed [blockStart block + 1 .. blockEnd block])
    listed n = case source n of
      (_, Bullet _) -> True
      (raw, Words) -> maybe False (not . T.null . labelRest) (labelOf False raw)
      _ -> False

-- | A bold label and nothing else (@**Milestone-specific criteria:**@).
labelAlone :: Regex
labelAlone = regex "\\A\\*\\*[^*]+:\\*\\*\\z|\\A\\*\\*[^*]+\\*\\*:\\z"
