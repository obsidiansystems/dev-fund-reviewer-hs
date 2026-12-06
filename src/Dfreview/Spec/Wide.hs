-- | The proposal-wide acceptance section: the parts of it that are one
-- milestone's own, and the rest, which is read for whom it is set.
module Dfreview.Spec.Wide
  ( Entry (..)
  , wideEntries
  , wideRest
  ) where

import Data.List (sortOn)
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, captures, matches, regex)
import Dfreview.Spec.Criteria (sectionDrafts)
import Dfreview.Spec.Draft (Draft (..))
import Dfreview.Spec.Labels (Label (..), labelOf)
import Dfreview.Spec.Page (Item (..), Line (..), Page, leadOf)
import Dfreview.Spec.Sections (Block (..), Layout (..), Section (..), within)
import Dfreview.Spec.Sections.Names (refOf)
import Dfreview.Spec.Walk (Source, sourceOf, walk)
import Dfreview.Types.Milestone (CriterionKind (..))

-- | A part of the proposal-wide acceptance section that is one
-- milestone's own.
data Entry = Entry
  { entryNumber :: Text
  , entryStart :: Int
  , entryEnd :: Int
  , entryDrafts :: [Draft]
  }

-- | A list item or a line that starts with one milestone.
data Opening = Opening
  { openingLine :: Int
  , openingIndent :: Int
  -- ^ How many blanks stand before it.
  , openingNumber :: Text
  -- ^ The milestone it names.
  , openingRest :: Maybe Text
  -- ^ For a name in bold, the text after it on the line.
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
wideEntries page layout block = sortOn entryStart (sections <> entriesOf 0 openings)
  where
    source = sourceOf page
    sections =
      [ Entry
          { entryNumber = sectionNumber s
          , entryStart = sectionStart s
          , entryEnd = min (sectionEnd s) (blockEnd block)
          , entryDrafts = sectionDrafts page layout s
          }
      | s <- layoutSections layout
      , block `within` sectionStart s
      ]
    covered = Set.fromList [n | e <- sections, n <- [entryStart e .. entryEnd e]]
    openings =
      [ found
      | n <- [blockStart block + 1 .. blockEnd block]
      , not (Set.member n covered)
      , Just found <- [opening n (source n)]
      ]
    starts = Set.fromList (map entryStart sections <> map openingLine openings)

    entriesOf _ [] = []
    entriesOf reached (o : more)
      -- an opening inside the entry before it is part of that entry
      | openingLine o <= reached = entriesOf reached more
      | otherwise =
          let end = entryEndOf source (openingLine o) (blockEnd block) (openingIndent o) starts
              drafts = [d{draftKind = Acceptance} | d <- walk (withoutName o) (openingLine o) end (Just Acceptance) Set.empty]
           in Entry{entryNumber = openingNumber o, entryStart = openingLine o, entryEnd = end, entryDrafts = drafts}
                : entriesOf end more

    -- the lines as the entry is read: its first line is a list item that
    -- holds what follows the bold name, or a blank line when nothing does
    withoutName o m
      | m /= openingLine o = source m
      | otherwise = case openingRest o of
          Nothing -> source m
          Just rest
            | T.null (T.strip rest) -> ("", Blank)
            | otherwise ->
                let indent = openingIndent o
                 in ( T.replicate indent " " <> "- " <> rest
                    , Bullet Item{itemIndent = indent, itemColumn = indent + 2, itemContent = rest}
                    )

-- | The opening that a line is, when it starts with one milestone.
opening :: Int -> (Text, Line) -> Maybe Opening
opening n (raw, what) = case what of
  Bullet item -> named (itemIndent item) (itemContent item) True
  Words -> named (leadOf raw) (T.strip raw) False
  _ -> Nothing
  where
    named indent body bullet = case captures boldName body of
      Just [name, rest] -> made indent (Just rest) <$> refOf (Md.plain name)
      _
        | bullet -> made indent Nothing <$> refOf (Md.plain (T.take 120 body))
        | otherwise -> Nothing
    made indent rest number =
      Opening{openingLine = n, openingIndent = indent, openingNumber = number, openingRest = rest}

-- | Bold words at the start, an optional colon, and the rest.
boldName :: Regex
boldName = regex "\\A\\*\\*([^*]{1,80}?)\\*\\*:?\\s*([\\s\\S]*)\\z"

-- | The last line of the list item or label on a line: the lines it wraps
-- onto and the items nested under it. It ends before the next entry, a
-- heading, a rule or a table, and before a line that stands no further in
-- and is a list item, a label, or the first line after a blank one.
entryEndOf :: Source -> Int -> Int -> Int -> Set Int -> Int
entryEndOf source first to indent starts = go (first + 1) first False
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
          (raw, Bullet _) | leadOf raw <= indent -> end
          (raw, Words) | leadOf raw <= indent && (blank || isJust (labelOf False raw)) -> end
          _ -> go (n + 1) n False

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
    hasList = any listed [blockStart block + 1 .. blockEnd block]
    listed n = case source n of
      (_, Bullet _) -> True
      (raw, Words) -> maybe False (not . T.null . labelRest) (labelOf False raw)
      _ -> False

-- | A bold label and nothing else (@**Milestone-specific criteria:**@).
labelAlone :: Regex
labelAlone = regex "\\A\\*\\*[^*]+:\\*\\*\\z|\\A\\*\\*[^*]+\\*\\*:\\z"
