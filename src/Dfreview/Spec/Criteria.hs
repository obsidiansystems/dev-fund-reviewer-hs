-- | The criteria of a section: the bullets under a deliverables label, the bullets
-- under an acceptance label, and the sentences of a table row's criteria cell.
-- Nested bullets belong to the item above them, and short items are left out.
module Dfreview.Spec.Criteria
  ( Draft (..)
  , sectionDrafts
  , blockDrafts
  , numberDrafts
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, matches, regexI)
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

-- | The criteria a section holds: a table row's cells as acceptance sentences,
-- or the lists under its labels.
sectionDrafts :: Text -> Section -> [Draft]
sectionDrafts text section = case sectionStyle section of
  TableRow -> concatMap (draftsOfText Acceptance (sectionStart section)) (sectionCells section)
  HeadingSection -> bulletDrafts True Deliverable text (sectionStart section + 1) (sectionEnd section)

-- | The criteria a proposal-wide acceptance section holds: its list items when it
-- has a list, else the sentences of its prose.
blockDrafts :: Text -> Block -> [Draft]
blockDrafts text block =
  let from = blockStart block + 1
      to = blockEnd block
      items = bulletDrafts False Acceptance text from to
   in if null items then proseDrafts Acceptance text from to else items

-- | The bullets between two lines, each with the label it falls under. With
-- @labelAware@, a label line or heading changes the kind of the items after it;
-- without it, every item takes the default kind.
bulletDrafts :: Bool -> CriterionKind -> Text -> Int -> Int -> [Draft]
bulletDrafts labelAware defaultKind text from to
  | from > to = []
  | otherwise = go from Nothing []
  where
    lineTexts = linesOf text
    headingsAt = Map.fromList [(Md.headingLine h, h) | h <- Md.headings text]
    itemsAt = Map.fromList [(Md.itemLine i, i) | i <- Md.listItems text, inRange (Md.itemLine i)]
    inRange n = from <= n && n <= to

    go n kind acc
      | n > to = reverse acc
      | otherwise = case Map.lookup n itemsAt of
          Just item -> itemStep n kind acc item
          Nothing -> lineStep n kind acc

    itemStep n kind acc item
      | not labelAware =
          go (n + 1) kind (itemDraft defaultKind item : acc)
      | otherwise =
          case labelOfText (Md.itemText item) of
            Just (found, rest) ->
              let kindHere = found
                  said = if T.null (T.strip rest) then [] else draftsOfText found n rest
                  nested = map (itemDraft found) (Md.itemChildren item)
               in go (n + 1) (Just kindHere) (reverse (said <> nested) <> acc)
            Nothing ->
              let d = itemDraft (fromMaybe defaultKind kind) item
               in go (n + 1) kind (d : acc)

    lineStep n kind acc
      | not labelAware = go (n + 1) kind acc
      | Just heading <- Map.lookup n headingsAt =
          go (n + 1) (kindOfLabel (Md.headingText heading)) acc
      | otherwise =
          case labelOfText (Md.plain (lineAt n)) of
            Just (found, rest) ->
              let said = if T.null (T.strip rest) then [] else draftsOfText found n rest
               in go (n + 1) (Just found) (reverse said <> acc)
            Nothing -> go (n + 1) kind acc

    lineAt n = fromMaybe "" (atIndex (n - 1) lineTexts)

atIndex :: Int -> [a] -> Maybe a
atIndex i xs
  | i < 0 = Nothing
  | otherwise = case drop i xs of
      (x : _) -> Just x
      [] -> Nothing

itemDraft :: CriterionKind -> Md.Item -> Draft
itemDraft kind item = Draft{draftKind = kind, draftText = itemWords item, draftLine = Md.itemLine item}

itemWords :: Md.Item -> Text
itemWords item =
  T.intercalate "; " (filter (not . T.null) (own : map itemWords (Md.itemChildren item)))
  where
    own = normalize (Md.itemText item)

normalize :: Text -> Text
normalize = T.unwords . T.words

draftsOfText :: CriterionKind -> Int -> Text -> [Draft]
draftsOfText kind line txt =
  [ Draft{draftKind = kind, draftText = sentence, draftLine = line}
  | sentence <- sentences (normalize txt)
  , not (T.null (T.strip sentence))
  ]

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
          starts = scanl (\(offset, _) (line, t) -> (offset + T.length t + 1, line)) (0, 0) parts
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

-- Labels -----------------------------------------------------------------

-- | @"Deliverables:"@ gives deliverables with no text; @"Acceptance Criteria: x"@
-- gives acceptance criteria and the text @x@.
labelOfText :: Text -> Maybe (CriterionKind, Text)
labelOfText txt =
  case T.breakOn ":" txt of
    (name, rest)
      | not (T.null rest) ->
          case kindOfLabel name of
            Just kind -> Just (kind, T.strip (T.drop 1 rest))
            Nothing -> Nothing
    _ -> Nothing

kindOfLabel :: Text -> Maybe CriterionKind
kindOfLabel raw
  | matches acceptanceLabel name = Just Acceptance
  | matches deliverableLabel name = Just Deliverable
  | otherwise = Nothing
  where
    name = cleanName raw

cleanName :: Text -> Text
cleanName = T.strip . T.dropWhile isMark . T.dropWhileEnd (\c -> isMark c || c == ':') . T.strip
  where
    isMark c = c == '*' || c == '_'

acceptanceLabel :: Regex
acceptanceLabel =
  regexI
    ( "^(?:(?:delivery|technical|functional|final|key|core|milestone|(?:milestone|project)[- ]specific)\\s+)?"
        <> "(?:acceptance(?:\\s+(?:criteria|conditions))?|adoption criteria|verification|success criteria"
        <> "|exit criteria|value metrics|done when|definition of done|kpis?|targets?)\\b"
    )

deliverableLabel :: Regex
deliverableLabel =
  regexI "^(?:(?:additional|other|core|key|technical|main)\\s+)?(?:deliverables?|outputs?)\\b(?!\\s+(?:type|format|category))"
