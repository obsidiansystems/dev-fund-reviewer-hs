-- | Reading Markdown with GitHub's own parser (@cmark-gfm@), which is the
-- only Markdown reader of the project.
--
-- Several questions are asked of the same parsed tree: what a reader sees
-- ('plain', 'headings', 'links', 'tables', 'listItems', 'fields'), and what
-- a reader does not see but the source holds ('hidden', 'visible'). Every
-- function here is a small fold over the tree; none keeps state and none
-- needs a network.
module Dfreview.Markdown
  ( Link (..)
  , links
  , Heading (..)
  , headings
  , Row (..)
  , Table (..)
  , tables
  , Item (..)
  , listItems
  , paragraphSpans
  , Outline (..)
  , outline
  , codeSpans
  , codeBlocks
  , plain
  , ownText
  , Hidden (..)
  , hidden
  , visible
  , fields
  , mentions
  ) where

import CMarkGFM (NodeType (..))
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown.Hidden (Hidden (..), hidden, visible)
import Dfreview.Markdown.Node (Node, childrenOf, everyNode, inlineText, lastLineOf, lineOf, parse, typeOf)
import Dfreview.Regex (Regex, allCaptures, regex)

-- | A link a reader can follow: a Markdown link, an autolink or a bare
-- address. Images and addresses inside code are left out.
data Link = Link {linkUrl :: Text, linkLabel :: Text, linkLine :: Int}
  deriving stock (Eq, Show)

-- | Every followable link, in document order, with the line it starts on.
links :: Text -> [Link]
links text =
  [ Link{linkUrl = url, linkLabel = label, linkLine = lineOf node}
  | node <- followable (parse text)
  , LINK url _ <- [typeOf node]
  , let label = T.strip (inlineText (childrenOf node))
  ]

-- | The nodes a reader can follow: everything but the inside of an image.
followable :: Node -> [Node]
followable node = case typeOf node of
  IMAGE _ _ -> []
  LINK _ _ -> node : concatMap followable (childrenOf node)
  _ -> concatMap followable (childrenOf node)

-- | A heading: its level, its reader-visible text, and the line it starts on.
data Heading = Heading {headingLevel :: Int, headingText :: Text, headingLine :: Int}
  deriving stock (Eq, Show)

-- | Every heading, in document order.
headings :: Text -> [Heading]
headings = headingsIn . parse

headingsIn :: Node -> [Heading]
headingsIn root =
  [ Heading{headingLevel = level, headingText = T.strip (inlineText (childrenOf node)), headingLine = lineOf node}
  | node <- everyNode root
  , HEADING level <- [typeOf node]
  ]

-- | One row of a table, with the line it starts on.
data Row = Row {rowCells :: [Text], rowLine :: Int}
  deriving stock (Eq, Show)

-- | A table: the plain text of its header cells and of each row's cells.
data Table = Table {tableHeader :: [Text], tableRows :: [Row]}
  deriving stock (Eq, Show)

-- | Every table, in document order. The first row is the header.
tables :: Text -> [Table]
tables = tablesIn . parse

tablesIn :: Node -> [Table]
tablesIn root =
  [ tableOf node
  | node <- everyNode root
  , TABLE _ <- [typeOf node]
  ]
  where
    tableOf node = case map rowOf (childrenOf node) of
      [] -> Table{tableHeader = [], tableRows = []}
      header : rows -> Table{tableHeader = rowCells header, tableRows = rows}
    rowOf node = Row{rowCells = map cellOf (childrenOf node), rowLine = lineOf node}
    cellOf cell = T.strip (inlineText (childrenOf cell))

-- | A list item: the plain text of its own paragraphs, and the items nested under it.
data Item = Item {itemText :: Text, itemLine :: Int, itemChildren :: [Item]}
  deriving stock (Eq, Show)

-- | The top-level items of every list, in document order.
listItems :: Text -> [Item]
listItems = itemsIn . parse

itemsIn :: Node -> [Item]
itemsIn = concatMap itemsOf . outerLists
  where
    outerLists node = case typeOf node of
      ITEM -> []
      LIST _ -> [node]
      _ -> concatMap outerLists (childrenOf node)
    itemsOf list = [itemOf node | node <- childrenOf list, ITEM <- [typeOf node]]
    itemOf item =
      Item
        (T.strip (T.intercalate " " (concatMap paragraphText (childrenOf item))))
        (lineOf item)
        (concatMap childItems (childrenOf item))
    paragraphText node = case typeOf node of
      PARAGRAPH -> [T.strip (inlineText (childrenOf node))]
      _ -> []
    childItems node = case typeOf node of
      ITEM -> [itemOf node]
      LIST _ -> [itemOf item | item <- childrenOf node, ITEM <- [typeOf item]]
      _ -> concatMap childItems (childrenOf node)

-- | The first and last line of each paragraph that is in no list, quote
-- or table: the running text of the document itself.
paragraphSpans :: Text -> [(Int, Int)]
paragraphSpans = paragraphsIn . parse

paragraphsIn :: Node -> [(Int, Int)]
paragraphsIn root = [(lineOf node, lastLineOf node) | node <- childrenOf root, PARAGRAPH <- [typeOf node]]

-- | The blocks of a text that a reader of its layout asks for. Each field
-- holds what the function named in its comment gives, and all four come
-- from one parse of the text.
data Outline = Outline
  { outlineHeadings :: [Heading]
  -- ^ 'headings'
  , outlineTables :: [Table]
  -- ^ 'tables'
  , outlineItems :: [Item]
  -- ^ 'listItems'
  , outlineParagraphs :: [(Int, Int)]
  -- ^ 'paragraphSpans'
  }

-- | Parse a text once and read its headings, tables, list items and
-- paragraphs.
outline :: Text -> Outline
outline text =
  Outline
    { outlineHeadings = headingsIn root
    , outlineTables = tablesIn root
    , outlineItems = itemsIn root
    , outlineParagraphs = paragraphsIn root
    }
  where
    root = parse text

-- | Each inline code span, with its line.
codeSpans :: Text -> [(Int, Text)]
codeSpans text =
  [(lineOf node, content) | node <- everyNode (parse text), CODE content <- [typeOf node]]

-- | Each fenced or indented code block, with its first line.
codeBlocks :: Text -> [(Int, Text)]
codeBlocks text =
  [(lineOf node, content) | node <- everyNode (parse text), CODE_BLOCK _ content <- [typeOf node]]

-- | What a reader sees of a piece of Markdown: no emphasis marks, a link's label for the link.
plain :: Text -> Text
plain = T.strip . inlineText . pure . parse

-- | A comment without the blocks it quotes from others ("> ..."), keeping line numbers.
ownText :: Text -> Text
ownText text = T.intercalate "\n" (map ownLine (T.splitOn "\n" (lf text)))
  where
    lf value = T.replace "\r\n" "\n" value
    ownLine line
      | ">" `T.isPrefixOf` T.stripStart line = ""
      | otherwise = line

-- | Labelled values: @**Champion:** x@ lines and two-cell table rows @| **Champion** | x |@.
fields :: Text -> [(Text, Text)]
fields text = concatMap fieldsOf (everyNode (parse text))
  where
    fieldsOf node = case typeOf node of
      PARAGRAPH -> maybe [] pure (paragraphField node)
      TABLE_ROW -> rowFields node
      _ -> []
    paragraphField node = case childrenOf node of
      strong : rest
        | STRONG <- typeOf strong
        , let raw = T.strip (inlineText (childrenOf strong))
        , let (beforeColon, colonAndAfter) = T.breakOn ":" raw
        , let name = T.strip beforeColon
        , let afterName = T.strip (T.drop 1 colonAndAfter)
        , let restText = T.strip (inlineText rest)
        , usableName name
        , not (T.null colonAndAfter) || ":" `T.isPrefixOf` restText
        , let restValue =
                if T.null colonAndAfter
                  then T.strip (T.dropWhile (== ':') restText)
                  else restText
        , let value = T.strip (T.unwords (filter (not . T.null) [afterName, restValue])) ->
            Just (name, value)
      _ -> Nothing
    rowFields node = case childrenOf node of
      [a, b]
        | let name = T.strip (T.dropWhileEnd (== ':') (T.strip (inlineText (childrenOf a))))
        , usableName name
        , let value = T.strip (inlineText (childrenOf b)) ->
            [(name, value)]
      _ -> []

-- | The logins mentioned as @\@login@ outside code.
mentions :: Text -> [Text]
mentions text = nub (concatMap textMentions [t | node <- everyNode (parse text), TEXT t <- [typeOf node]])
  where
    textMentions t =
      [ login
      | capture <- allCaptures mentionPattern t
      , login <- capture
      , not (T.null login)
      , T.last login /= '-'
      ]

mentionPattern :: Regex
mentionPattern = regex "(?<![A-Za-z0-9_@-])@([A-Za-z0-9][A-Za-z0-9-]{0,38})"

usableName :: Text -> Bool
usableName name =
  not (T.null name)
    && T.length name <= 60
    && not ("*" `T.isInfixOf` name)
    && not ("|" `T.isInfixOf` name)
    && T.toLower name `notElem` ["field", "name"]
    && not (T.all (`elem` ("-: " :: String)) name)
