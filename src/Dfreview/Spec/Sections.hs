-- | The milestone sections of a proposal file, or of an issue body: the headings that
-- name a milestone, and the rows of a table that has a milestone column and a column
-- of criteria. Each section records its number, title and the lines it takes.
module Dfreview.Spec.Sections
  ( SectionStyle (..)
  , Section (..)
  , Block (..)
  , milestoneSections
  , findSection
  , acceptanceBlocks
  , headingRange
  ) where

import Data.List (dropWhileEnd, find, findIndex, sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, captures, matches, regexI)
import Dfreview.Spec.Reference (numKey)
import Dfreview.Text (linesOf)

-- | The last line that holds more than blanks.
lastContentLine :: Text -> Int
lastContentLine = length . dropWhileEnd (T.null . T.strip) . linesOf

-- | How a section was written.
data SectionStyle
  = -- | A heading such as @## Milestone 2: SDK@.
    HeadingSection
  | -- | One row of a table with a milestone column and a criteria column.
    TableRow
  deriving stock (Eq, Show)

-- | One milestone's place in a proposal or issue body. Lines are 1-based and
-- inclusive; a table row is one line.
data Section = Section
  { sectionNumber :: Text
  -- ^ The milestone's number, normalised: @"2"@, @"3b"@.
  , sectionTitle :: Text
  -- ^ What follows the number, without its separator.
  , sectionStart :: Int
  -- ^ Its first line, 1-based.
  , sectionEnd :: Int
  -- ^ Its last line, 1-based.
  , sectionStyle :: SectionStyle
  -- ^ Whether a heading or a table row gave it.
  , sectionCells :: [Text]
  -- ^ The criteria cells of a table row; empty for a heading section.
  }
  deriving stock (Eq, Show)

-- | A run of lines under a heading: the proposal-wide acceptance section.
data Block = Block
  { blockStart :: Int
  -- ^ The heading's line.
  , blockEnd :: Int
  -- ^ The last line under the heading.
  , blockTitle :: Text
  -- ^ The heading's text.
  }
  deriving stock (Eq, Show)

-- | Every milestone section of a text, in line order.
milestoneSections :: Text -> [Section]
milestoneSections text = sortOn sectionStart (headingSections text <> tableSections text)

headingSections :: Text -> [Section]
headingSections text =
  [ Section
      { sectionNumber = numKey number
      , sectionTitle = title
      , sectionStart = line
      , sectionEnd = end
      , sectionStyle = HeadingSection
      , sectionCells = []
      }
  | h <- hs
  , Just (number, title) <- [headingMilestone (Md.headingText h)]
  , let line = Md.headingLine h
        end = maybe total (subtract 1) (nextHeading hs h)
  ]
  where
    hs = Md.headings text
    total = lastContentLine text

nextHeading :: [Md.Heading] -> Md.Heading -> Maybe Int
nextHeading hs h =
  listToMaybe
    [ Md.headingLine n
    | n <- hs
    , Md.headingLine n > Md.headingLine h
    , Md.headingLevel n <= Md.headingLevel h
    ]

-- | @"## Milestone 2 (Performance Based): SDK"@ gives @"2"@ and @"SDK"@.
headingMilestone :: Text -> Maybe (Text, Text)
headingMilestone raw =
  case captures headingRegex (clean raw) of
    Just [number, rest]
      | separator (T.stripStart rest)
      , not (rangeFollows (T.stripStart rest)) ->
          Just (numKey number, titleFrom rest)
    _ -> Nothing
  where
    separator r = T.null r || T.head r `elem` (":.-–—(" :: String)

tableSections :: Text -> [Section]
tableSections text =
  [ Section
      { sectionNumber = numKey number
      , sectionTitle = titleFrom rest
      , sectionStart = Md.rowLine r
      , sectionEnd = Md.rowLine r
      , sectionStyle = TableRow
      , sectionCells = [cellAt i (Md.rowCells r) | i <- criteria]
      }
  | t <- Md.tables text
  , Just milestoneAt <- [findIndex (matches milestoneHeader) (Md.tableHeader t)]
  , let criteria = [i | (i, h) <- zip [0 :: Int ..] (Md.tableHeader t), i /= milestoneAt, isCriteriaColumn h]
  , not (null criteria)
  , r <- Md.tableRows t
  , let cell = cellAt milestoneAt (Md.rowCells r)
  , Just (number, rest) <- [rowMilestone cell]
  , not (rangeFollows rest)
  ]

-- | @"1. Report Bot"@ gives @"1"@ and @". Report Bot"@; @"M2: SDK"@ gives @"2"@.
rowMilestone :: Text -> Maybe (Text, Text)
rowMilestone cell =
  case captures rowRegex (clean cell) of
    Just [number, rest] -> Just (numKey number, rest)
    _ -> Nothing

-- | A row that names several milestones, such as @"1-2"@: the bot reads one
-- milestone's section at a time, so the row ties none.
rangeFollows :: Text -> Bool
rangeFollows =
  matches
    ( regexI
        ( "^\\s*(?:[-–—/&,]|\\.\\.|and\\b|to\\b)\\s*(?:m\\s*)?#?\\s*"
            <> "[A-LN-Z]?\\d{1,2}(?:\\.\\d+)?[a-z]?\\s*(?:$|[:.\\-–—(])"
        )
    )

cellAt :: Int -> [Text] -> Text
cellAt i cells = fromMaybe "" (listToMaybe (drop i cells))

milestoneHeader :: Regex
milestoneHeader = regexI "^(?:mileston(?:e)?s?|m|phase|stage|tranche)\\b"

-- | Whether a table column holds criteria: an acceptance-like column, or a
-- deliverables column. Payment, deadline and amount columns do not.
isCriteriaColumn :: Text -> Bool
isCriteriaColumn header =
  not (matches reject header)
    && (matches acceptance header || matches deliverable header)
  where
    reject = regexI "\\b(?:payments?|paid|amount|funding|budget|price|cost|payout|deadline|date|timeline|cc)\\b"
    acceptance =
      regexI "^(?:acceptance|done when|definition of done|success criteria|exit criteria|verification)\\b|acceptance criteria"
    deliverable = regexI "\\bdeliverables?\\b(?! ?(?:type|format|category))"

-- | The section of the milestone an issue names, when exactly one section has
-- its number. A table row inside that milestone's own heading is part of it,
-- not a second section.
findSection :: Text -> [Section] -> Maybe Section
findSection number sections =
  case filter (not . insideSameHeading) same of
    [one] -> Just one
    _ -> Nothing
  where
    key = numKey number
    same = filter ((== key) . numKey . sectionNumber) sections
    insideSameHeading s =
      sectionStyle s == TableRow
        && any
          ( \h ->
              sectionStyle h == HeadingSection
                && sectionStart h < sectionStart s
                && sectionStart s <= sectionEnd h
          )
          same

-- | The proposal-wide acceptance sections: headings that start with
-- @Acceptance@ and lie outside every milestone section.
acceptanceBlocks :: Text -> [Section] -> [Block]
acceptanceBlocks text sections =
  [ Block{blockStart = line, blockEnd = end, blockTitle = T.strip (Md.headingText h)}
  | h <- hs
  , matches acceptanceHeading (clean (Md.headingText h))
  , let line = Md.headingLine h
  , not (any (contains line) sections)
  , let end = maybe total (subtract 1) (nextHeading hs h)
  ]
  where
    hs = Md.headings text
    total = lastContentLine text
    contains line s = sectionStart s <= line && line <= sectionEnd s

acceptanceHeading :: Regex
acceptanceHeading = regexI "^(?:\\d+(?:\\.\\d+)*[.)]?\\s+)?acceptance\\b"

-- | The first and last line of the heading at a line, to the line before the
-- next heading at its level or above.
headingRange :: Text -> Int -> Maybe (Int, Int)
headingRange text line = do
  h <- find ((== line) . Md.headingLine) hs
  let total = lastContentLine text
  pure (line, maybe total (subtract 1) (nextHeading hs h))
  where
    hs = Md.headings text

-- Patterns ---------------------------------------------------------------

headingRegex :: Regex
headingRegex =
  regexI
    ( "^(?:\\*{1,2}\\s*)?(?:mileston(?:e)?s?|phase|stage|tranche|m)(?=\\s*#?\\s*[A-LN-Z]?\\d)"
        <> "\\s*#?\\s*([A-LN-Z]?\\d+(?:\\.\\d+)?[a-z]?)(.*)$"
    )

rowRegex :: Regex
rowRegex =
  regexI
    ( "^(?:(?:mileston(?:e)?s?|phase|stage|tranche)\\s*)?(?:m(?=\\s*#?\\s*\\d)\\s*)?"
        <> "#?\\s*([A-LN-Z]?\\d+(?:\\.\\d+)?[a-z]?)(.*)$"
    )

-- | @" - Report Bot"@ gives @"Report Bot"@; @" (Performance Based)"@ gives
-- @"Performance Based"@.
titleFrom :: Text -> Text
titleFrom rest =
  let t = T.strip (T.dropWhile (`elem` (":.-–— " :: String)) rest)
   in case T.stripPrefix "(" t of
        Just after ->
          let (inside, close) = T.breakOn ")" after
              tailText = T.strip (T.dropWhile (`elem` (":.-–— " :: String)) (T.drop 1 close))
           in if T.null tailText then T.strip inside else tailText
        Nothing -> t

clean :: Text -> Text
clean = T.strip . T.dropAround (== '*') . T.strip
