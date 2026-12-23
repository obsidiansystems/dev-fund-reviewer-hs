-- | The blocks of a parsed text that a reader of its layout asks for:
-- headings, tables, the lines on which list items start, rules and code
-- blocks. Each function is one walk over the tree.
module Dfreview.Markdown.Blocks
  ( Heading (..)
  , headingsIn
  , Seen (..)
  , seenOf
  , seenLines
  , Row (..)
  , Table (..)
  , tableRowLines
  , tablesIn
  , itemLinesIn
  , ruleLinesIn
  , codeBlocksIn
  ) where

import CMarkGFM (NodeType (..))
import Data.Char (isSpace)
import Data.List (mapAccumL)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown.Node (Node, childrenOf, everyNode, inlineText, knownLine, lastLineOf, lineOf, typeOf)
import Dfreview.Page (htmlToText)

-- | A heading: its level, its reader-visible text, and the line it starts on.
data Heading = Heading {headingLevel :: Int, headingText :: Text, headingLine :: Int}
  deriving stock (Eq, Show)

-- | Every heading, in document order.
headingsIn :: Node -> [Heading]
headingsIn root =
  [ Heading{headingLevel = level, headingText = T.strip (inlineText (childrenOf node)), headingLine = lineOf node}
  | node <- everyNode root
  , HEADING level <- [typeOf node]
  ]

-- | Text as a reader sees it, and the same text with every character of
-- inline code replaced by a blank. A reader of sentences looks for their
-- ends in the second, so that a full stop inside code ends none, and cuts
-- the first at the same places.
--
-- Unlike 'inlineText', this reading keeps the text of an HTML block
-- without its tags, as a page shows it, and reads a @\<br>@ tag as a blank.
data Seen = Seen {seenText :: Text, seenMasked :: Text}
  deriving stock (Eq, Show)

-- | What a reader sees of some nodes, without the blanks around it.
seenOf :: [Node] -> Seen
seenOf = fst . seenLines

-- | What a reader sees of some nodes, and where its lines are: for each
-- piece of the text whose line the parser gives, the place in the text
-- where the piece starts and that line. The places come in order.
seenLines :: [Node] -> (Seen, [(Int, Int)])
seenLines nodes = (trimmed text masked, [(max 0 (place - lead), line) | (place, line) <- marks])
  where
    (broken, brokenMasked, marks) = joined (concatMap pieces nodes)
    -- outside a table cell, a <br> tag is a blank
    blanked = T.map (\c -> if c == '\n' then ' ' else c)
    text = blanked broken
    masked = blanked brokenMasked
    lead = T.length (T.takeWhile isSpace text)

-- | Two texts of one length without the blanks around the first: the
-- second is cut at the same places, so the two still match.
trimmed :: Text -> Text -> Seen
trimmed text masked = Seen{seenText = cut text, seenMasked = cut masked}
  where
    cut = T.take (T.length (T.strip text)) . T.drop (T.length (T.takeWhile isSpace text))

-- | A piece of reader-visible text.
data Piece = Piece
  { pieceLine :: Maybe Int
  -- ^ Its line, when the parser gives one.
  , pieceText :: Text
  , pieceMasked :: Text
  -- ^ The text with inline code blanked.
  }

-- | The pieces of a node, in order. A @\<br>@ tag is a line feed here,
-- which the callers turn into a blank or cut at.
pieces :: Node -> [Piece]
pieces node = case typeOf node of
  TEXT value -> [same value]
  CODE value -> [(same value){pieceMasked = T.replicate (T.length value) " "}]
  SOFTBREAK -> [same " "]
  LINEBREAK -> [same " "]
  IMAGE _ _ -> []
  HTML_INLINE tag -> [same "\n" | T.toLower (T.filter (not . isSpace) tag) `elem` ["<br>", "<br/>"]]
  HTML_BLOCK html -> [same (T.unwords (T.lines (htmlToText html)) <> " ")]
  CODE_BLOCK _ _ -> []
  PARAGRAPH -> spaced
  HEADING _ -> spaced
  ITEM -> spaced
  TABLE_ROW -> spaced
  TABLE_CELL -> spaced
  BLOCK_QUOTE -> spaced
  _ -> concatMap pieces (childrenOf node)
  where
    same value = Piece{pieceLine = knownLine node, pieceText = value, pieceMasked = value}
    spaced = concatMap pieces (childrenOf node) <> [Piece{pieceLine = Nothing, pieceText = " ", pieceMasked = " "}]

-- | The pieces as one text and one masked text, with the place and line
-- of each piece that has a line.
joined :: [Piece] -> (Text, Text, [(Int, Int)])
joined found = (T.concat (map pieceText found), T.concat (map pieceMasked found), catMaybes marks)
  where
    (_, marks) = mapAccumL (\place piece -> (place + T.length (pieceText piece), fmap (place,) (pieceLine piece))) 0 found

-- | One row of a table.
data Row = Row
  { rowCells :: [Text]
  -- ^ The plain text of each cell.
  , rowLine :: Int
  -- ^ The line the row is on.
  , rowParts :: [[Seen]]
  -- ^ Each cell as the parts that its @\<br>@ tags divide it into. A cell
  -- with no such tag has one part.
  }
  deriving stock (Eq, Show)

-- | A table: the plain text of its header cells, its rows, and the line
-- its header is on.
data Table = Table {tableHeader :: [Text], tableRows :: [Row], tableLine :: Int}
  deriving stock (Eq, Show)

-- | The lines on which a table's rows stand, its header's first.
tableRowLines :: Table -> [Int]
tableRowLines table = tableLine table : map rowLine (tableRows table)

-- | Every table, in document order. The first row is the header.
tablesIn :: Node -> [Table]
tablesIn root =
  [ tableOf node
  | node <- everyNode root
  , TABLE _ <- [typeOf node]
  ]
  where
    tableOf node = case map rowOf (childrenOf node) of
      [] -> Table{tableHeader = [], tableRows = [], tableLine = lineOf node}
      header : rows -> Table{tableHeader = rowCells header, tableRows = rows, tableLine = lineOf node}
    rowOf node =
      Row
        { rowCells = map (T.strip . inlineText . childrenOf) (childrenOf node)
        , rowLine = lineOf node
        , rowParts = map (cellParts . childrenOf) (childrenOf node)
        }
    -- a cell is cut at its <br> tags, wherever in its emphasis they stand
    cellParts nodes =
      let (text, masked, _) = joined (concatMap pieces nodes)
       in zipWith trimmed (T.splitOn "\n" text) (T.splitOn "\n" masked)

-- | The lines on which a list item starts, at any depth.
itemLinesIn :: Node -> [Int]
itemLinesIn root = [lineOf node | node <- everyNode root, ITEM <- [typeOf node]]

-- | The lines that are thematic breaks: @---@, @***@ or @___@.
ruleLinesIn :: Node -> [Int]
ruleLinesIn root = [lineOf node | node <- everyNode root, THEMATIC_BREAK <- [typeOf node]]

-- | The first and last line of each code block, fenced or indented.
codeBlocksIn :: Node -> [(Int, Int)]
codeBlocksIn root = [(lineOf node, lastLineOf node) | node <- everyNode root, CODE_BLOCK _ _ <- [typeOf node]]
