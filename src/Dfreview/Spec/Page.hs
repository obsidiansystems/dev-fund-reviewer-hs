-- | A proposal file, an issue body or a README as its reader goes through
-- it: line by line, with what GitHub's Markdown parser makes of each line.
--
-- The text is parsed once, when the page is made. What a reader does not
-- see is taken out first ('Dfreview.Markdown.visible'), and the lines of
-- fenced code are blanked, so neither is read as a criterion or as a
-- README's words. A quote is read as if the text said it itself. Line
-- numbers stay those of the text.
module Dfreview.Spec.Page
  ( Page (..)
  , pageOf
  , lineAt
  , lineCount
  , Line (..)
  , Item (..)
  , classify
  , leadOf
  ) where

import Control.Applicative ((<|>))
import Data.Char (isDigit, isSpace)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector (Vector)
import Data.Vector qualified as V
import Dfreview.Markdown qualified as Md
import Dfreview.Text (isFence)

-- | A text and the blocks of it.
data Page = Page
  { pageLines :: Vector Text
  -- ^ The lines in order. Line 1 is at index 0.
  , pageHeadings :: Map Int Md.Heading
  -- ^ Each heading, under the line it is on.
  , pageTables :: [Md.Table]
  -- ^ Every table, in order.
  , pageTableLines :: Map Int Md.Table
  -- ^ Each line of a table, with the table it is of.
  , pageItemLines :: Set Int
  -- ^ The lines on which a list item starts, at any depth.
  , pageRuleLines :: Set Int
  -- ^ The lines that are thematic breaks.
  , pageQuoteLines :: Set Int
  -- ^ The lines that start with the mark of a quote.
  }

-- | Parse a text.
pageOf :: Text -> Page
pageOf text =
  Page
    { pageLines = V.imap mask shown
    , pageHeadings = Map.fromList [(Md.headingLine h, h) | h <- Md.outlineHeadings blocks]
    , pageTables = tables
    , pageTableLines = Map.fromList [(n, t) | t <- tables, n <- [Md.tableLine t .. lastLineOf t]]
    , pageItemLines = Set.fromList (Md.outlineItemLines blocks)
    , pageRuleLines = Set.fromList (Md.outlineRuleLines blocks)
    , pageQuoteLines = Set.fromList [n | (n, line) <- zip [1 ..] written, ">" `T.isPrefixOf` line]
    }
  where
    -- the two Unicode line separators would end a line in the middle of a sentence
    lineSep c = c == '\x2028' || c == '\x2029'
    view = T.map (\c -> if lineSep c then ' ' else c) (Md.visible text)
    written = map (T.dropWhileEnd (== '\r')) (T.splitOn "\n" view)
    shown = V.fromList (map unquoted written)
    blocks = Md.outline view
    tables = Md.outlineTables blocks
    -- a table with no rows still has the line under its header
    lastLineOf t = foldl' max (Md.tableLine t + 1) (map Md.rowLine (Md.tableRows t))
    -- an indented code block is left as text; a fenced one is blanked
    fenced =
      Set.fromList
        [ n
        | (from, to) <- Md.outlineCodeBlocks blocks
        , isFence (fromMaybe "" (shown V.!? (from - 1)))
        , n <- [from .. to]
        ]
    mask index line = if Set.member (index + 1) fenced then "" else line

-- | A line without the marks of the quotes that it stands in. An amendment
-- may quote the proposal that it changes, with its milestones. A line that
-- starts with @>=@ goes on with a sentence.
unquoted :: Text -> Text
unquoted line = case T.stripPrefix ">" line of
  Just rest | not ("=" `T.isPrefixOf` rest) -> unquoted (fromMaybe rest (T.stripPrefix " " rest))
  _ -> line

-- | A line by its number, counted from 1. It is empty when the page has
-- no such line.
lineAt :: Page -> Int -> Text
lineAt page n = fromMaybe "" (pageLines page V.!? (n - 1))

-- | How many lines the page has.
lineCount :: Page -> Int
lineCount = V.length . pageLines

-- | What a line is, as the reader of criteria tells lines apart.
data Line
  = -- | Nothing but blanks, or a line of fenced code.
    Blank
  | Heading Md.Heading
  | -- | A thematic break, or a line that starts with a pipe and is in no table.
    Rule
  | -- | The header line of a table.
    TableHead Md.Table
  | -- | Any other line of a table.
    TableRest
  | -- | The first line of a list item.
    Bullet Item
  | -- | Any other line: the text of a paragraph, or a line that a list item
    -- or a paragraph wraps onto.
    Words

-- | The first line of a list item.
data Item = Item
  { itemIndent :: Int
  -- ^ How many blanks stand before its marker.
  , itemColumn :: Int
  -- ^ How many characters stand before its text: a paragraph indented
  -- that far is part of the item.
  , itemContent :: Text
  -- ^ The text after the marker.
  }

-- | What the line with this number is.
classify :: Page -> Int -> Line
classify page n
  | Just table <- Map.lookup n (pageTableLines page) = if Md.tableLine table == n then TableHead table else TableRest
  | T.null trimmed = Blank
  | Just heading <- Map.lookup n (pageHeadings page) = Heading heading
  | Set.member n (pageRuleLines page) || "|" `T.isPrefixOf` trimmed = Rule
  | Set.member n (pageItemLines page)
  , Just content <- afterMarker (T.stripStart raw) =
      Bullet Item{itemIndent = leadOf raw, itemColumn = T.length raw - T.length content, itemContent = content}
  | otherwise = Words
  where
    raw = lineAt page n
    trimmed = T.strip raw

-- | How many blanks a line starts with.
leadOf :: Text -> Int
leadOf = T.length . T.takeWhile isSpace

-- | What follows the marker of a list item on its first line: a hyphen, a
-- plus sign or an asterisk, or a number with a full stop or a bracket.
afterMarker :: Text -> Maybe Text
afterMarker line = bulletMarker <|> numberedMarker
  where
    bulletMarker = case T.uncons line of
      Just (c, rest) | c `elem` ("-+*" :: String) -> content rest
      _ -> Nothing
    numberedMarker = case T.uncons afterDigits of
      Just (c, rest) | not (T.null digits), c `elem` (".)" :: String) -> content rest
      _ -> Nothing
    (digits, afterDigits) = T.span isDigit line
    content rest = case T.uncons rest of
      Nothing -> Just ""
      Just (c, _)
        | isSpace c -> Just (T.stripStart rest)
        | otherwise -> Nothing
