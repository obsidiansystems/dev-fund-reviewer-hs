-- | The milestone sections of a proposal file: the headings and bold lines
-- that name a milestone, and the rows of a table that has a milestone
-- column and a column of criteria. Also the proposal-wide acceptance
-- sections and the amendments.
--
-- Three kinds of section are told apart, and tried in this order when an
-- issue's milestone is looked for ("Dfreview.Spec.Find"):
--
-- * a heading that the Fund's milestone tracker cuts an issue from
--   (@### Milestone 2: SDK@);
-- * any other heading or bold line that names a milestone
--   (@## Milestone 2 (Performance Based)@, @### M1: Design@, @## Phase 1: ...@);
-- * a row of a table.
--
-- A heading or a row that names several milestones (@### Milestone 1-2: Core@)
-- gives a section for each of them, on the same lines.
module Dfreview.Spec.Sections
  ( SectionStyle (..)
  , Section (..)
  , Block (..)
  , Layout (..)
  , layoutOf
  , within
  , refOf
  , trackerTitle
  , sectionWord
  ) where

import Data.List (findIndex, mapAccumR)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, captures, firstGroups, matches, regex, regexI, replaceAll)
import Dfreview.Spec.Labels (columnKind)
import Dfreview.Spec.Page (Page (..), lineAt, lineCount)
import Dfreview.Spec.Reference (Several (..), listAfter, milestoneWord, numberPattern, shortWord, titleFrom)

-- | How a section was written.
data SectionStyle
  = -- | A heading that the Fund's tracker cuts an issue from.
    TrackerHeading
  | -- | Another heading, or a line in bold.
    OtherHeading
  | -- | One row of a table with a milestone column and a criteria column.
    TableRow
  deriving stock (Eq, Show)

-- | One milestone's place in a proposal. Lines are counted from 1 and both
-- ends are included; a table row is one line.
data Section = Section
  { sectionNumber :: Text
  -- ^ The milestone's number as written: @"2"@, @"3b"@.
  , sectionTitle :: Text
  -- ^ What follows the number, without its separator.
  , sectionStart :: Int
  , sectionEnd :: Int
  , sectionStyle :: SectionStyle
  , sectionNames :: [Text]
  -- ^ Every milestone that the heading or row names, when it names more
  -- than one; empty otherwise.
  , sectionReplacement :: Bool
  -- ^ Whether an amendment wrote this section to replace the milestone's
  -- original one. Either its heading says so (@Replacement Milestone 1@,
  -- @Milestone 2 (Amended)@), or it stands under a heading that names an
  -- amendment.
  }
  deriving stock (Eq, Show)

-- | A heading and its lines, to the line before the next heading at its
-- level or above.
data Block = Block
  { blockStart :: Int
  , blockEnd :: Int
  , blockHeading :: Text
  }
  deriving stock (Eq, Show)

-- | The sections of a page.
data Layout = Layout
  { layoutSections :: [Section]
  -- ^ The milestone sections: tracker headings, then other headings and
  -- bold lines, then table rows, each in the page's order.
  , layoutWide :: [Block]
  -- ^ The proposal-wide acceptance sections: headings that start with
  -- "Acceptance" outside every milestone section.
  , layoutAmendments :: [Block]
  -- ^ The sections whose heading names an amendment.
  }

-- | Whether a line lies in a block, under its heading.
within :: Block -> Int -> Bool
within block line = blockStart block < line && line <= blockEnd block

-- | Read a page's sections.
layoutOf :: Page -> Layout
layoutOf page = Layout{layoutSections = sections, layoutWide = wide, layoutAmendments = amendments}
  where
    tracker = trackerSections page
    taken = Set.fromList (map sectionStart tracker)
    found = tracker <> looseSections page taken <> rowSections page
    amendments = blocks page (matches amendHeading)
    -- a milestone heading inside an "## Amendment ..." section replaces the original
    sections = [if any (`within` sectionStart s) amendments then s{sectionReplacement = True} else s | s <- found]
    wide =
      [ b
      | b <- blocks page (matches acceptHeading)
      , not (any (\s -> sectionStart s <= blockStart b && blockStart b <= sectionEnd s) sections)
      ]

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
headingSpans page = snd (mapAccumR spanOf Map.empty (Map.elems (pageHeadings page)))
  where
    -- The walk goes from the last heading to the first. It carries, for
    -- each level, the line of the nearest heading of that level further down.
    spanOf nearest h =
      let below = [line | (level, line) <- Map.toList nearest, level <= Md.headingLevel h]
          end = maybe (lineCount page) (subtract 1 . minimum) (nonEmpty below)
       in (Map.insert (Md.headingLevel h) (Md.headingLine h) nearest, (h, end))

-- | One section for each milestone that a heading or a row names.
copies :: [Text] -> Section -> [Section]
copies names s = [s{sectionNumber = number, sectionNames = if length names > 1 then names else []} | number <- names]

-- | The sections of the headings that the Fund's tracker cuts issues
-- from. Such a section ends at the next one, at a heading of the first
-- three levels that says neither "acceptance" nor "deliverable", and at a
-- heading above the milestone's own level.
trackerSections :: Page -> [Section]
trackerSections page = concat (reverse (close (lineCount page) (foldl' step (Nothing, []) (Map.elems (pageHeadings page)))))
  where
    -- the sections made so far are kept with the newest first
    close end (open, done) = maybe done (\(names, title, start, _) -> copies names (section title start end) : done) open
    section title start end =
      Section
        { sectionNumber = ""
        , sectionTitle = title
        , sectionStart = start
        , sectionEnd = end
        , sectionStyle = TrackerHeading
        , sectionNames = []
        , sectionReplacement = False
        }
    step state@(open, _) h =
      let line = Md.headingLine h
          raw = lineAt page line
          lower = T.toLower raw
       in case trackerMilestone raw of
            Just (names, title) ->
              -- a range or a list the bot cannot read gives no section, and the heading still ends the one before it
              ( if null names then Nothing else Just (names, Md.plain (T.dropWhileEnd (== '*') title), line, Md.headingLevel h)
              , close (line - 1) state
              )
            Nothing -> case open of
              Just (_, _, _, level)
                | (Md.headingLevel h <= 3 && not ("acceptance" `T.isInfixOf` lower) && not ("deliverable" `T.isInfixOf` lower))
                    || Md.headingLevel h < level ->
                    (Nothing, close (line - 1) state)
              _ -> state

-- | The milestones and the title of a heading that the tracker cuts an
-- issue from. A range or a list after the number names each of its
-- milestones, titled with what follows it (@### Milestone 1-2: Core@); one
-- the bot cannot read names none. A hyphen that starts the title is no
-- range: @### Milestone 2-4 Weeks: Build@ is Milestone 2.
trackerMilestone :: Text -> Maybe ([Text], Text)
trackerMilestone raw = case firstGroups trackerHead raw of
  Just (whole, [lead, number, _]) ->
    let after = T.drop (T.length lead + T.length number) raw
     in Just $ case namedAfter number after False of
          Nothing -> ([number], dropStars (T.stripEnd (T.drop (T.length whole) raw)))
          Just several ->
            (fromMaybe [] (severalNumbers several), dropStars (titleFrom (T.drop (severalLength several) after)))
  _ -> Nothing
  where
    dropStars = replaceAll (regex "\\*{1,2}\\z") ""

-- | The title that the tracker gives the issue it cuts from a heading:
-- what follows the separator after the number.
trackerTitle :: Text -> Maybe Text
trackerTitle raw = case firstGroups trackerHead raw of
  Just (whole, _) -> Just (Md.plain (T.dropWhileEnd (== '*') (T.stripEnd (T.drop (T.length whole) raw))))
  Nothing -> Nothing

-- | The heading pattern of the Fund's milestone tracker: the text up to
-- the number, the number, and what stands between it and the title.
trackerHead :: Regex
trackerHead = regex "\\A(#{2,4}\\s+(?:\\*{1,2}\\s*)?[Mm]ilestone\\s*)(\\d+(?:\\.\\d+)?)(\\s*(?:\\*{1,2}\\s*)?[:.\\-–—])"

-- | The range or the list after the number of a heading or a row, only
-- where a title separator or the end follows it. Otherwise what follows
-- the number starts the title.
namedAfter :: Text -> Text -> Bool -> Maybe Several
namedAfter first rest plural = case listAfter first rest plural of
  Just several | matches listEnd (T.drop (severalLength several) rest) -> Just several
  _ -> Nothing

listEnd :: Regex
listEnd = regex "\\A\\s*(?:\\*{1,2}\\s*)?(?:\\z|[:.\\-–—(])"

-- | What a heading or a bold line names when it names milestones: the
-- milestones, the rest of the line, and whether it is a replacement.
data Named = Named
  { namedNumbers :: [Text]
  , namedRest :: Text
  , namedReplacement :: Bool
  }

-- | The milestones a heading's or a bold line's words name:
-- @Milestone 3 (GTM)@ and @M1: Design@ do, and @Phase 2 build state@ and
-- @Phase 1 Funding Requested: ...@ do not.
nameOf :: Text -> Maybe Named
nameOf words0 = case captures looseMilestone name of
  Just [word, number, after] ->
    let list = namedAfter number after ("s" `T.isSuffixOf` T.toLower word)
        rest = maybe after (\several -> T.drop (severalLength several) after) list
     in if matches titleSeparator rest
          then
            Just
              Named
                { namedNumbers = maybe [number] (fromMaybe [] . severalNumbers) list
                , namedRest = rest
                , namedReplacement = isJust replaced || matches replacementNote rest
                }
          else Nothing
  _ -> Nothing
  where
    seen = Md.plain words0
    replaced = fmap fst (firstGroups replacementWord seen)
    name = maybe seen (\word -> T.drop (T.length word) seen) replaced

-- | The sections of the headings that the tracker does not cut, and of
-- milestone lines in bold. A heading's section runs to the next heading at
-- its level or above. A bold line's runs to the next heading or the next
-- milestone line in bold.
looseSections :: Page -> Set.Set Int -> [Section]
looseSections page taken = concat (snd (mapAccumR sectionOf (Map.empty, Nothing) marks))
  where
    headingMarks = [(Md.headingLine h, Just (Md.headingLevel h), nameOf (Md.headingText h)) | h <- Map.elems (pageHeadings page)]
    boldMarks =
      [ (n, Nothing, Just named)
      | n <- [1 .. lineCount page]
      , not (Map.member n (pageHeadings page))
      , let line = T.strip (lineAt page n)
      , "**" `T.isPrefixOf` line
      , Just [inside] <- [captures boldLine line]
      , Just named <- [nameOf inside]
      ]
    marks = Map.elems (Map.fromList [(n, mark) | mark@(n, _, _) <- headingMarks <> boldMarks])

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
          made = case named of
            Just found
              | not (Set.member n taken) ->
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
            _ -> []
       in (carried, made)

-- | The sections of the rows of every table that has a milestone column
-- and a column of criteria. A row that names several milestones
-- (@| 1-2 |@) is each of theirs; one the bot cannot read is none.
rowSections :: Page -> [Section]
rowSections page =
  [ made
  | table <- pageTables page
  , Just at <- [findIndex (matches milestoneColumn) (Md.tableHeader table)]
  , or [isJust (columnKind header) | (i, header) <- zip [0 :: Int ..] (Md.tableHeader table), i /= at]
  , row <- Md.tableRows table
  , Just [word, number, after] <- [captures rowLabel (fromMaybe "" (listToMaybe (drop at (Md.rowCells row))))]
  , let list = namedAfter number after ("s" `T.isSuffixOf` T.toLower word)
  , made <-
      copies
        (maybe [number] (fromMaybe [] . severalNumbers) list)
        Section
          { sectionNumber = ""
          , sectionTitle = titleFrom (maybe after (\several -> T.drop (severalLength several) after) list)
          , sectionStart = Md.rowLine row
          , sectionEnd = Md.rowLine row
          , sectionStyle = TableRow
          , sectionNames = []
          , sectionReplacement = False
          }
  ]

-- | The one milestone a label starts with (@Milestone 2@,
-- @M1 (keys repository)@); none when it starts with no milestone or with
-- several (@Milestones 1-3@, @M1\/M2@), or with a milestone and the later
-- ones (@Milestone 3+@).
refOf :: Text -> Maybe Text
refOf label = case firstGroups refStart label of
  Just (whole, [word, number])
    | not ("+" `T.isSuffixOf` whole)
    , Nothing <- listAfter number (T.drop (T.length whole) label) ("s" `T.isSuffixOf` T.toLower word) ->
        Just number
  _ -> Nothing

-- | "phase", "stage" or "tranche" where a section is written with that
-- word in its heading, its bold line or its row; else nothing.
sectionWord :: Page -> Section -> Maybe Text
sectionWord page s = case fmap T.toLower found of
  Just word | word `elem` ["phase", "stage", "tranche"] -> Just word
  _ -> Nothing
  where
    line = lineAt page (sectionStart s)
    found = case sectionStyle s of
      TableRow -> do
        table <- Map.lookup (sectionStart s) (pageTableLines page)
        at <- findIndex (matches milestoneColumn) (Md.tableHeader table)
        row <- listToMaybe [r | r <- Md.tableRows table, Md.rowLine r == sectionStart s]
        let inRow = case captures rowLabel (fromMaybe "" (listToMaybe (drop at (Md.rowCells row)))) of
              Just (word : _) | not (T.null word) -> Just word
              _ -> Nothing
            inHeader = fmap fst (firstGroups milestoneColumn (fromMaybe "" (listToMaybe (drop at (Md.tableHeader table)))))
        maybe inHeader Just inRow
      _ ->
        let words0 = case Map.lookup (sectionStart s) (pageHeadings page) of
              Just h -> Md.headingText h
              Nothing -> maybe "" (Md.plain . T.concat) (captures boldLine (T.strip line))
            name = replaceAll replacementWord "" words0
         in case captures looseMilestone name of
              Just (word : _) -> Just word
              _ -> Nothing

-- Patterns ---------------------------------------------------------------

-- | A milestone word and its number at the start, and the rest. The word
-- is "milestone", "phase", "stage", "tranche" or the short "M".
looseMilestone :: Regex
looseMilestone =
  regexI ("\\A(" <> milestoneWord <> "|phase|stage|tranche|" <> shortWord <> ")\\s*#?\\s*(" <> numberPattern <> ")\\+?(?=\\W|\\z)(.*)\\z")

-- | The same in a table cell, where the word may be missing.
rowLabel :: Regex
rowLabel =
  regexI ("\\A(" <> milestoneWord <> "|phase|stage|tranche|" <> shortWord <> ")?\\s*#?\\s*(" <> numberPattern <> ")\\+?(?=\\W|\\z)(.*)\\z")

-- | The header of a table's milestone column.
milestoneColumn :: Regex
milestoneColumn = regexI ("\\A(" <> milestoneWord <> "|m|phase|stage|tranche)\\b")

-- | A line that is bold words and nothing else, with an optional colon.
boldLine :: Regex
boldLine = regex "\\A\\*\\*([^*]+?)\\*\\*:?\\z"

-- | A word before a milestone in a heading, which says that the section
-- replaces the milestone's original one.
replacementWord :: Regex
replacementWord =
  regexI
    ( "\\A(?:replacement|replacing|amended|revised|updated|new)\\s+(?=(?:"
        <> milestoneWord
        <> "|phase|stage|tranche)\\s*#?\\s*[A-LN-Z]?\\d|m\\s*#?\\s*\\d)"
    )

-- | The same, written after the number: @Milestone 2 (Amended)@.
replacementNote :: Regex
replacementNote = regexI "\\A\\s*\\((?:replacement|amended|revised|updated)\\)"

-- | What must follow a milestone's number in a heading: a separator, or nothing.
titleSeparator :: Regex
titleSeparator = regex "\\A\\s*(?:\\z|[:.\\-–—(])"

acceptHeading :: Regex
acceptHeading = regexI "\\A(?:\\d+(?:\\.\\d+)*[.)]?\\s+)?acceptance\\b"

amendHeading :: Regex
amendHeading = regexI "\\bamend(?:ment|ments|ed)?\\b"

-- | A label that starts with a milestone: its word, or the short "M", and
-- its number.
refStart :: Regex
refStart = regexI ("\\A(?:(" <> milestoneWord <> ")\\s*#?\\s*|m(?=\\d))(" <> numberPattern <> ")\\+?(?=\\W|\\z)")
