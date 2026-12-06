-- | The criteria of a milestone's section.
--
-- A section written under a heading holds labels ("Dfreview.Spec.Labels").
-- Under a criteria label, each list item is a criterion, and the items
-- nested under it are joined into its text. A sentence written under the
-- label without a list is a criterion too. A table in the section gives a
-- criterion for each cell of its deliverables and acceptance columns.
-- Anything that is not under a criteria label is not a criterion.
--
-- A section with no criteria label at all is read as a plain list: every
-- item is a deliverable.
--
-- A section that is a table row gives the sentences of its criteria cells.
module Dfreview.Spec.Criteria
  ( Draft (..)
  , sectionDrafts
  , blockDrafts
  , numberDrafts
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Spec.Labels (Label (..), columnKind, itemLabel, kindOfLabel, lineLabel)
import Dfreview.Spec.Sections (Block (..), Section (..), SectionStyle (..))
import Dfreview.Spec.Sentences (sentences)
import Dfreview.Text (linesOf)
import Dfreview.Types.Milestone (Criterion (..), CriterionKind (..))

-- | One criterion before it is numbered.
data Draft = Draft
  { draftKind :: CriterionKind
  -- ^ Whether it is a deliverable or an acceptance criterion.
  , draftText :: Text
  -- ^ What a reader sees, with nested bullets joined in.
  , draftLine :: Int
  -- ^ The line it starts on.
  }
  deriving stock (Eq, Show)

-- | The criteria a section holds.
sectionDrafts :: Text -> Section -> [Draft]
sectionDrafts text section = case sectionStyle section of
  TableRow -> concat [cellDrafts kind (sectionStart section) cell | (kind, cell) <- sectionCells section]
  HeadingSection ->
    let from = sectionStart section + 1
        to = sectionEnd section
        labelled = labelledDrafts text from to
     in if null labelled then plainDrafts text from to else labelled

-- | The criteria a proposal-wide acceptance section holds: its list items when it
-- has a list, else the sentences of its prose.
blockDrafts :: Text -> Block -> [Draft]
blockDrafts text block =
  let from = blockStart block + 1
      to = blockEnd block
      items = map (itemDraft Acceptance) (topItems text from to)
   in if null items then proseDrafts Acceptance text from to else items

-- | The top-level list items that start between two lines.
topItems :: Text -> Int -> Int -> [Md.Item]
topItems text from to = [item | item <- Md.listItems text, from <= Md.itemLine item, Md.itemLine item <= to]

-- | A section with no criteria label: every item is a deliverable, unless
-- the item is itself a label of some other kind.
plainDrafts :: Text -> Int -> Int -> [Draft]
plainDrafts text from to =
  [ itemDraft Deliverable item
  | item <- topItems text from to
  , isNothing (itemLabel (lineAt (linesOf text) (Md.itemLine item)) (Md.itemText item))
  ]

-- | The criteria under the labels of a section, between two lines. The
-- walk goes line by line and remembers which kind of list is open, if any.
labelledDrafts :: Text -> Int -> Int -> [Draft]
labelledDrafts text from to
  | from > to = []
  | otherwise = go from Nothing []
  where
    sourceLines = linesOf text
    headingsAt = Map.fromList [(Md.headingLine h, h) | h <- Md.headings text]
    itemsAt = Map.fromList [(Md.itemLine i, i) | i <- topItems text from to]
    -- for each line of a paragraph outside every list, the paragraph's last line
    paragraphEnd = Map.fromList [(n, end) | (start, end) <- Md.paragraphSpans text, n <- [start .. end]]
    rowsAt = Map.fromList [(line, cells) | (line, cells) <- criteriaRows text, from <= line, line <= to]
    raw n = lineAt sourceLines n

    go :: Int -> Maybe CriterionKind -> [Draft] -> [Draft]
    go n open acc
      | n > to = reverse acc
      | Just item <- Map.lookup n itemsAt = case itemLabel (raw n) (Md.itemText item) of
          Just (Criteria kind, rest) ->
            let said = cellDrafts kind n rest
                nested = map (itemDraft kind) (Md.itemChildren item)
             in go (n + 1) (Just kind) (reverse (said <> nested) <> acc)
          Just (Other, _) -> go (n + 1) Nothing acc
          Nothing -> go (n + 1) open (maybe acc (\kind -> itemDraft kind item : acc) open)
      | Just heading <- Map.lookup n headingsAt = go (n + 1) (kindOfLabel (Md.headingText heading)) acc
      | Just cells <- Map.lookup n rowsAt =
          go (n + 1) open (reverse (concat [cellDrafts kind n cell | (kind, cell) <- cells]) <> acc)
      | Just (label, rest) <- lineLabel (raw n) = case label of
          Criteria kind -> go (n + 1) (Just kind) (reverse (cellDrafts kind n rest) <> acc)
          Other -> go (n + 1) Nothing acc
      | Just kind <- open
      , Just end <- Map.lookup n paragraphEnd =
          -- sentences written under the label without a list, as far as
          -- the paragraph goes or the next label in it
          let lastLine = last' n (takeWhile (isNothing . lineLabel . raw) [n + 1 .. min end to])
           in go (lastLine + 1) open (reverse (proseDrafts kind text n lastLine) <> acc)
      | otherwise = go (n + 1) open acc

    last' fallback = foldl' (\_ x -> x) fallback

-- | The rows of every table that has a column of deliverables or of
-- acceptance criteria: each row's line, and its cells in those columns
-- with their kinds.
criteriaRows :: Text -> [(Int, [(CriterionKind, Text)])]
criteriaRows text =
  [ (Md.rowLine row, [(kind, cell) | (Just kind, cell) <- zip kinds (Md.rowCells row)])
  | table <- Md.tables text
  , let kinds = map columnKind (Md.tableHeader table)
  , any isJust kinds
  , row <- Md.tableRows table
  ]

-- | The criteria of a table cell, or of the text after a label on its
-- line: a deliverable is the cell as it stands, and acceptance criteria
-- are its sentences.
cellDrafts :: CriterionKind -> Int -> Text -> [Draft]
cellDrafts kind line cell = case kind of
  Deliverable -> [Draft{draftKind = kind, draftText = whole, draftLine = line} | not (T.null whole)]
  Acceptance ->
    [ Draft{draftKind = kind, draftText = sentence, draftLine = line}
    | sentence <- sentences whole
    , not (T.null (T.strip sentence))
    ]
  where
    whole = normalize cell

lineAt :: [Text] -> Int -> Text
lineAt sourceLines n
  | n < 1 = ""
  | otherwise = fromMaybe "" (listToMaybe (drop (n - 1) sourceLines))

itemDraft :: CriterionKind -> Md.Item -> Draft
itemDraft kind item = Draft{draftKind = kind, draftText = itemWords item, draftLine = Md.itemLine item}

-- | An item's words, followed by those of the items nested under it. The
-- nested items are separated from the item and from each other by
-- semicolons. When the item ends in a colon, a space separates it from
-- the first nested item instead.
itemWords :: Md.Item -> Text
itemWords item
  | T.null nested = own
  | T.null own = nested
  | ":" `T.isSuffixOf` own = own <> " " <> nested
  | otherwise = own <> "; " <> nested
  where
    own = normalize (Md.itemText item)
    nested = T.intercalate "; " (filter (not . T.null) (map itemWords (Md.itemChildren item)))

normalize :: Text -> Text
normalize = T.unwords . T.words

-- | The criteria numbered @D1@, @D2@, ... and then @A1@, @A2@, ... Items
-- shorter than eight characters are left out.
numberDrafts :: [Draft] -> [Criterion]
numberDrafts drafts =
  ofKind Deliverable "D" <> ofKind Acceptance "A"
  where
    kept = filter (\d -> T.length (T.strip (draftText d)) >= 8) drafts
    ofKind kind prefix =
      zipWith (make kind prefix) [1 :: Int ..] (filter ((== kind) . draftKind) kept)
    make kind prefix i d =
      Criterion
        { criterionId = prefix <> T.pack (show i)
        , criterionKind = kind
        , criterionText = draftText d
        , criterionLine = draftLine d
        }

-- | The sentences of the prose between two lines, each with the line it
-- starts on. Headings and table rows are not prose.
proseDrafts :: CriterionKind -> Text -> Int -> Int -> [Draft]
proseDrafts kind text from to
  | from > to = []
  | otherwise = concatMap paragraph (paragraphs (zip [from .. to] (drop (from - 1) (linesOf text))))
  where
    headingLines = [Md.headingLine h | h <- Md.headings text]
    paragraph part =
      let parts =
            [ (line, T.strip (Md.plain t))
            | (line, t) <- part
            , not (T.null (T.strip t))
            , line `notElem` headingLines
            , not ("|" `T.isPrefixOf` T.strip t)
            ]
          joined = T.intercalate " " (map snd parts)
          -- where each line starts in the joined paragraph
          starts = zip (scanl (\offset (_, t) -> offset + T.length t + 1) 0 parts) (map fst parts)
          lineFor offset = foldl' (\current (o, line) -> if o <= offset then line else current) 0 starts
          go _ [] = []
          go offset (s : rest) =
            let (before, _) = T.breakOn s (T.drop offset joined)
                at = offset + T.length before
             in Draft{draftKind = kind, draftText = s, draftLine = lineFor at} : go (at + T.length s) rest
       in if T.null joined then [] else go 0 (sentences joined)

paragraphs :: [(Int, Text)] -> [[(Int, Text)]]
paragraphs [] = []
paragraphs rows =
  let (part, rest) = break (T.null . T.strip . snd) rows
      rest' = dropWhile (T.null . T.strip . snd) rest
   in [part | not (null part)] <> paragraphs rest'
