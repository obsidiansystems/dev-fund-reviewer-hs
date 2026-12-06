-- | The Markdown tree and the small walks every reader of it shares.
--
-- @cmark-gfm@ parses with source positions, so every node says the line it
-- starts on. The rest is here: the children of a node, every node in
-- document order, and the reader-visible text of inline content.
module Dfreview.Markdown.Node
  ( Node
  , parse
  , typeOf
  , childrenOf
  , lineOf
  , knownLine
  , lastLineOf
  , everyNode
  , inlineText
  ) where

import CMarkGFM
  ( Node (..)
  , NodeType (..)
  , PosInfo (..)
  , commonmarkToNode
  , extAutolink
  , extStrikethrough
  , extTable
  , extTaskList
  , optSourcePos
  )
import Data.Text (Text)
import Data.Text qualified as T

-- | Parse Markdown as GitHub does: tables, autolinks, strikethrough and
-- task lists, with the line each block and each inline node starts on.
parse :: Text -> Node
parse = commonmarkToNode [optSourcePos] [extTable, extAutolink, extStrikethrough, extTaskList]

-- | What kind of block or inline this node is.
typeOf :: Node -> NodeType
typeOf (Node _ nodeType _) = nodeType

-- | The nodes directly under this one, in order.
childrenOf :: Node -> [Node]
childrenOf (Node _ _ children) = children

-- | The line this node starts on, counted from 1.
lineOf :: Node -> Int
lineOf (Node (Just position) _ _) = startLine position
lineOf (Node Nothing _ _) = 1

-- | The line this node starts on, when the parser says. It says for every
-- block and for most inline nodes, and not for a line break.
knownLine :: Node -> Maybe Int
knownLine (Node position _ _) = fmap startLine position

-- | The line this node ends on, counted from 1.
lastLineOf :: Node -> Int
lastLineOf (Node (Just position) _ _) = endLine position
lastLineOf (Node Nothing _ _) = 1

-- | This node and every node under it, in document order.
everyNode :: Node -> [Node]
everyNode node = node : concatMap everyNode (childrenOf node)

-- | The reader-visible text of inline content: marks dropped, code kept,
-- and inline HTML (a tag or a comment) left out.
inlineText :: [Node] -> Text
inlineText = T.concat . map piece
  where
    piece node = case typeOf node of
      TEXT value -> value
      CODE value -> value
      SOFTBREAK -> " "
      LINEBREAK -> " "
      IMAGE _ _ -> ""
      HTML_INLINE _ -> ""
      HTML_BLOCK _ -> ""
      CODE_BLOCK _ _ -> ""
      PARAGRAPH -> spaced node
      HEADING _ -> spaced node
      ITEM -> spaced node
      TABLE_ROW -> spaced node
      TABLE_CELL -> spaced node
      BLOCK_QUOTE -> spaced node
      _ -> inlineText (childrenOf node)
    spaced node = inlineText (childrenOf node) <> " "
