-- | The milestone sections of a proposal file: the headings and bold lines
-- that name a milestone, and the rows of a table that has a milestone
-- column and a column of criteria. A proposal with none of these may list
-- its milestones by number under a sentence that says so. Also the
-- proposal-wide acceptance sections and the amendments.
--
-- Four kinds of section are told apart, and tried in this order when an
-- issue's milestone is looked for ("Dfreview.Spec.Find"):
--
-- * a heading that the Fund's milestone tracker cuts an issue from
--   (@### Milestone 2: SDK@);
-- * any other heading or bold line that names a milestone
--   (@## Milestone 2 (Performance Based)@, @### M1: Design@, @## Phase 1: ...@);
-- * a row of a table;
-- * an item of a numbered list, where a proposal has none of the others.
--
-- A heading or a row that names several milestones (@### Milestone 1-2: Core@)
-- gives a section for each of them, on the same lines.
module Dfreview.Spec.Sections
  ( module Dfreview.Spec.Section
  , Layout (..)
  , layoutOf
  , sectionWord
  ) where

import Control.Applicative ((<|>))
import Data.List (elemIndex, findIndex, mapAccumR)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, captures, firstGroups, matches, regexI, replaceAll)
import Dfreview.Spec.Labels (columnKind)
import Dfreview.Spec.Page (Page (..), lineAt, lineCount)
import Dfreview.Spec.Reference (Several (..), numKey, titleFrom)
import Dfreview.Spec.Section
import Dfreview.Spec.Sections.Listed (listSections)
import Dfreview.Spec.Sections.Names
  ( Named (..)
  , boldLine
  , looseMilestone
  , milestoneColumn
  , nameOf
  , namedAfter
  , replacementWord
  , rowLabel
  )
import Dfreview.Spec.Sections.Tracker (trackerSections)

-- | The sections of a page.
data Layout = Layout
  { layoutSections :: [Section]
  -- ^ The milestone sections: tracker headings, then other headings and
  -- bold lines, then table rows, each in the page's order. Where there are
  -- none of these, the items of a numbered list.
  , layoutWide :: [Block]
  -- ^ The proposal-wide acceptance sections: headings that start with
  -- "Acceptance" or "Delivery and Acceptance" outside every milestone
  -- section. Titles in bold count as headings where 'headingSpans' says so.
  , layoutAmendments :: [Block]
  -- ^ The sections whose heading, or such a title, names an amendment.
  }

-- | Read a page's sections.
layoutOf :: Page -> Layout
layoutOf page = Layout{layoutSections = sections, layoutWide = wide, layoutAmendments = amendments}
  where
    tracker = trackerSections page
    taken = Set.fromList (map sectionStart tracker)
    named = tracker <> looseSections page taken <> rowSections page
    found = if null named then listSections page else named
    amendments = blocks page (matches amendHeading)
    inAmendment s = any (`within` sectionStart s) amendments
    markReplacement s = if inAmendment s then s{sectionReplacement = True} else s
    -- a milestone heading inside an "## Amendment ..." section replaces the original
    sections = withoutOldText page (map markReplacement found)
    insideSection b = any (\s -> sectionStart s <= blockStart b && blockStart b <= sectionEnd s) sections
    wide = filter (not . insideSection) (blocks page (matches acceptHeading))

-- | The sections without those in a quote whose milestone the page also
-- writes itself, since the quote then holds the old text of it. An original
-- and the replacement that an amendment wrote for it are told apart.
withoutOldText :: Page -> [Section] -> [Section]
withoutOldText page sections = [s | s <- sections, not (quoted s && Set.member (key s) written)]
  where
    written = Set.fromList [key s | s <- sections, not (quoted s)]
    key s = (sectionReplacement s, numKey (sectionNumber s))
    quoted s = Set.member (sectionStart s) (pageQuoteLines page)

-- | Each heading whose text passes a test, with its lines.
blocks :: Page -> (Text -> Bool) -> [Block]
blocks page test =
  [ Block{blockStart = Md.headingLine h, blockEnd = end, blockHeading = Md.headingText h}
  | (h, end) <- headingSpans page
  , test (Md.headingText h)
  ]

-- | Each heading with the last line of what stands under it: the line
-- before the next heading of its level or of a higher one, or else the
-- page's last line.
headingSpans :: Page -> [(Md.Heading, Int)]
headingSpans page = snd (mapAccumR spanOf Map.empty titles)
  where
    headings = pageHeadings page
    -- a proposal with no heading, or with one alone for its title, writes its titles in bold
    titles
      | Map.size headings < 2 = Map.elems (headings <> Map.fromList [(n, inBold n text) | (n, text) <- boldLines page])
      | otherwise = Map.elems headings
    -- below a heading of any level
    inBold n text = Md.Heading{Md.headingLine = n, Md.headingLevel = 7, Md.headingText = text}
    -- The walk goes from the last heading to the first. It carries, for
    -- each level, the line of the nearest heading of that level further down.
    spanOf nearest h =
      let below = [line | (level, line) <- Map.toList nearest, level <= Md.headingLevel h]
          end = maybe (lineCount page) (subtract 1 . minimum) (nonEmpty below)
       in (Map.insert (Md.headingLevel h) (Md.headingLine h) nearest, (h, end))

-- | The sections of the headings that the tracker does not cut, and of
-- milestone lines in bold. A heading's section runs to the next heading at
-- its level or above. A bold line's runs to the next heading or the next
-- milestone line in bold.
looseSections :: Page -> Set.Set Int -> [Section]
looseSections page taken = concat (snd (mapAccumR sectionOf (Map.empty, Nothing) marks))
  where
    headingMarks = [(Md.headingLine h, Just (Md.headingLevel h), nameOf (Md.headingText h)) | h <- Map.elems (pageHeadings page)]
    boldMarks = [(n, Nothing, Just named) | (n, inside) <- boldLines page, Just named <- [nameOf inside]]
    marks = Map.elems (Map.fromList (map (\mark@(n, _, _) -> (n, mark)) (headingMarks <> boldMarks)))

    -- The walk goes from the last mark to the first. It carries the line
    -- of the nearest heading of each level, and of the nearest milestone
    -- line in bold, further down.
    sectionOf (nearest, nearestBold) (n, level, named) =
      let below = case level of
            Just l -> [line | (k, line) <- Map.toList nearest, k <= l]
            Nothing -> Map.elems nearest <> maybe [] pure nearestBold
          end = maybe (lineCount page) (subtract 1 . minimum) (nonEmpty below)
          carried = case level of
            Just l -> (Map.insert l n nearest, nearestBold)
            Nothing -> (nearest, if isJust named then Just n else nearestBold)
       in (carried, maybe [] (makeLooseSection n end) named)
    makeLooseSection n end found
      | Set.member n taken = []
      | otherwise =
          copies
            (namedNumbers found)
            Section
              { sectionNumber = ""
              , sectionTitle = titleFrom (namedRest found)
              , sectionStart = n
              , sectionEnd = end
              , sectionStyle = OtherHeading
              , sectionNames = []
              , sectionReplacement = namedReplacement found
              }

-- | The lines that are words in bold and nothing else, and are in no
-- heading, with these words.
boldLines :: Page -> [(Int, Text)]
boldLines page =
  [ (n, inside)
  | n <- [1 .. lineCount page]
  , not (Map.member n (pageHeadings page))
  , let line = T.strip (lineAt page n)
  , "**" `T.isPrefixOf` line
  , Just [inside] <- [captures boldLine line]
  ]

-- | The sections of the rows of every table that has a milestone column
-- and a column of criteria. A row that names several milestones
-- (@| 1-2 |@) is each of theirs; one the bot cannot read is none.
rowSections :: Page -> [Section]
rowSections page =
  [ made
  | table <- pageTables page
  , Just at <- [findIndex (matches milestoneColumn) (Md.tableHeader table)]
  , let otherHeaders = [h | (i, h) <- zip [0 :: Int ..] (Md.tableHeader table), i /= at]
  , any (isJust . columnKind) otherHeaders
  , row <- Md.tableRows table
  , Just [word, number, after] <- [captures rowLabel (cellAt at row) <|> numberedApart table at row]
  , let list = namedAfter number after ("s" `T.isSuffixOf` T.toLower word)
  , let template =
          Section
            { sectionNumber = ""
            , sectionTitle = titleFrom (maybe after (\several -> T.drop (severalLength several) after) list)
            , sectionStart = Md.rowLine row
            , sectionEnd = Md.rowLine row
            , sectionStyle = TableRow
            , sectionNames = []
            , sectionReplacement = False
            }
  , made <- copies (maybe [number] (fromMaybe [] . severalNumbers) list) template
  ]

-- | What 'rowLabel' gives for a row whose milestone has its number in a
-- column of its own, under the header @#@: the word, the number, and what
-- follows it, with the milestone's name after a colon.
numberedApart :: Md.Table -> Int -> Md.Row -> Maybe [Text]
numberedApart table at row = do
  column <- elemIndex "#" (Md.tableHeader table)
  [word, number, after] <- captures rowLabel (cellAt column row)
  pure [word, number, after <> ": " <> cellAt at row]

-- | The text of a row's cell, by its place; empty where the row is shorter.
cellAt :: Int -> Md.Row -> Text
cellAt at row = fromMaybe "" (listToMaybe (drop at (Md.rowCells row)))

-- | "phase", "stage" or "tranche" where a section is written with that
-- word in its heading, its bold line or its row; else nothing.
sectionWord :: Page -> Section -> Maybe Text
sectionWord page s = case fmap T.toLower found of
  Just word | word `elem` ["phase", "stage", "tranche"] -> Just word
  _ -> Nothing
  where
    found = case sectionStyle s of
      TableRow -> tableWordAt
      _ -> headingWordAt
    tableWordAt = do
      table <- Map.lookup (sectionStart s) (pageTableLines page)
      at <- findIndex (matches milestoneColumn) (Md.tableHeader table)
      row <- listToMaybe [r | r <- Md.tableRows table, Md.rowLine r == sectionStart s]
      let inRow = case captures rowLabel (cellAt at row) of
            Just (word : _) | not (T.null word) -> Just word
            _ -> Nothing
          inHeader = fmap fst (firstGroups milestoneColumn (fromMaybe "" (listToMaybe (drop at (Md.tableHeader table)))))
      inRow <|> inHeader
    headingWordAt =
      let line = lineAt page (sectionStart s)
          words0 = case Map.lookup (sectionStart s) (pageHeadings page) of
            Just h -> Md.headingText h
            Nothing -> maybe "" (Md.plain . T.concat) (captures boldLine (T.strip line))
          name = replaceAll replacementWord "" words0
       in case captures looseMilestone name of
            Just (word : _) -> Just word
            _ -> Nothing

-- Patterns ---------------------------------------------------------------

acceptHeading :: Regex
acceptHeading = regexI "\\A(?:\\d+(?:\\.\\d+)*[.)]?\\s+)?(?:delivery\\s+(?:and|&)\\s+)?acceptance\\b"

amendHeading :: Regex
amendHeading = regexI "\\bamend(?:ment|ments|ed)?\\b"
