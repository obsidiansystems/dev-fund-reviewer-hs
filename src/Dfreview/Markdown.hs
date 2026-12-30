-- | Reading Markdown with GitHub's own parser (@cmark-gfm@), which is the
-- only Markdown reader of the project.
--
-- Several questions are asked of the same parsed tree: what a reader sees
-- ('plain', 'headings', 'links', 'images', 'tables', 'fields'), and what a
-- reader does not see but the source holds ('hidden', 'visible'). Every
-- function here is a small fold over the tree; none keeps state and none
-- needs a network. 'outline' answers several of these questions from one
-- parse.
module Dfreview.Markdown
  ( Link (..)
  , links
  , images
  , lineOfLink
  , withoutEndMarks
  , Heading (..)
  , headings
  , hasSection
  , Row (..)
  , Table (..)
  , tableRowLines
  , tables
  , Seen (..)
  , seen
  , seenWithLines
  , Outline (..)
  , outline
  , linesOutsideCode
  , shownLines
  , codeSpans
  , codeBlocks
  , codeTexts
  , plain
  , ownText
  , Hidden (..)
  , hidden
  , visible
  , isHiddenChar
  , shownChars
  , shownFile
  , renderedPath
  , markdownPath
  , fields
  , mentions
  ) where

import CMarkGFM (NodeType (..))
import Data.Char (isDigit, isLetter)
import Data.Ix (inRange)
import Data.List (group, nub, sort, tails)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown.Blocks
  ( Heading (..)
  , Row (..)
  , Seen (..)
  , Table (..)
  , codeBlocksIn
  , headingsIn
  , itemLinesIn
  , ruleLinesIn
  , seenLines
  , seenOf
  , tableRowLines
  , tablesIn
  )
import Dfreview.Markdown.Hidden (Hidden (..), hidden, htmlTextOf, isHiddenChar, markdownPath, renderedPath, shownChars, shownFile, visible)
import Dfreview.Markdown.Node (Node, childrenOf, everyNode, inlineText, lineOf, parse, typeOf)
import Dfreview.Regex (Regex, allCaptures, regex)
import Dfreview.Text (lineRange)
import Text.HTML.TagSoup (Tag (..), canonicalizeTags, innerText, isTagCloseName, parseTags)

-- | A link a reader can follow, which is a Markdown link, an autolink or a
-- bare address ('links'), or an image that a text embeds ('images'). An
-- address inside code is neither.
data Link = Link {linkUrl :: Text, linkLabel :: Text, linkLine :: Int}
  deriving stock (Eq, Show)

-- | Every followable link, in document order, with the line it starts on.
links :: Text -> [Link]
links text = [linkTo url node | node <- followable (parse text), LINK url _ <- [typeOf node]]

-- | Every image in Markdown, in document order, with its alternative text as
-- the label and the line it starts on. One in HTML is left out.
images :: Text -> [Link]
images text = [linkTo url node | node <- everyNode (parse text), IMAGE url _ <- [typeOf node]]

-- | The link or the image that a node is, with this address.
linkTo :: Text -> Node -> Link
linkTo url node = Link{linkUrl = url, linkLabel = T.strip (inlineText (childrenOf node)), linkLine = lineOf node}

-- | The line of a text on which one of its links starts.
lineOfLink :: Text -> Link -> Text
lineOfLink text link = fromMaybe "" (lineRange (linkLine link) (linkLine link) text)

-- | The nodes a reader can follow: everything but the inside of an image.
followable :: Node -> [Node]
followable node = case typeOf node of
  IMAGE _ _ -> []
  LINK _ _ -> node : concatMap followable (childrenOf node)
  _ -> concatMap followable (childrenOf node)

-- | An address, a word or a sentence without the full stops, commas,
-- colons, semicolons, question marks, exclamation marks and marks of
-- emphasis that end one in a text. GitHub leaves them out when it links a
-- bare address.
withoutEndMarks :: Text -> Text
withoutEndMarks = T.dropWhileEnd (`elem` (".,:;!?*_~" :: String))

-- | Every heading, in document order.
headings :: Text -> [Heading]
headings = headingsIn . parse

-- | Whether a Markdown file has the section that an address of its page on
-- GitHub names at its end, as @quick-start@ in @README.md#quick-start@: a
-- heading, in Markdown or in HTML, or a tag with that @id@ or @name@.
--
-- GitHub makes this name from the heading's text, in lower case, with
-- hyphens for the spaces and without most other marks, and adds @-1@, @-2@
-- and so on where a heading is repeated. So the names are compared by their
-- letters and digits alone.
hasSection :: Text -> Text -> Bool
hasSection text section = lettersOf section `elem` concatMap numbered (group (sort names))
  where
    names = map lettersOf (map headingText (headingsIn root) <> htmlNames root)
    root = parse text
    numbered same = zipWith (<>) same suffixes
    suffixes = "" : map (T.pack . show) [1 :: Int ..]
    -- not isAlphaNum, which takes a sign such as "²" for a number
    lettersOf = T.filter (\c -> isLetter c || isDigit c) . T.toLower

-- | The names that the HTML of a Markdown file gives its sections: the text
-- of each heading, and the @id@ and the @name@ of any tag.
htmlNames :: Node -> [Text]
htmlNames root = headingTexts <> anchors
  where
    headingTexts =
      [ innerText (takeWhile (not . isTagCloseName name) inside)
      | (TagOpen name _ : inside) <- tails tags
      , name `elem` headingTags
      ]
    anchors =
      [ value
      | TagOpen _ attributes <- tags
      , (attribute, value) <- attributes
      , attribute == "id" || attribute == "name"
      ]
    tags = concatMap (canonicalizeTags . parseTags) (mapMaybe htmlTextOf (everyNode root))

-- | The tags of a heading in HTML.
headingTags :: [Text]
headingTags = ["h1", "h2", "h3", "h4", "h5", "h6"]

-- | Every table, in document order. The first row is the header.
tables :: Text -> [Table]
tables = tablesIn . parse

-- | The blocks of a text that a reader of its layout asks for, all from
-- one parse of the text.
data Outline = Outline
  { outlineHeadings :: [Heading]
  -- ^ Every heading, in document order.
  , outlineTables :: [Table]
  -- ^ Every table, in document order.
  , outlineItemLines :: [Int]
  -- ^ The lines on which a list item starts, at any depth.
  , outlineRuleLines :: [Int]
  -- ^ The lines that are thematic breaks.
  , outlineCodeBlocks :: [(Int, Int)]
  -- ^ The first and last line of each code block.
  }

-- | Parse a text once and read its blocks.
outline :: Text -> Outline
outline text =
  Outline
    { outlineHeadings = headingsIn root
    , outlineTables = tablesIn root
    , outlineItemLines = itemLinesIn root
    , outlineRuleLines = ruleLinesIn root
    , outlineCodeBlocks = codeBlocksIn root
    }
  where
    root = parse text

-- | The lines of a text that no code block holds, each with its number,
-- counted from 1.
linesOutsideCode :: Text -> [(Int, Text)]
linesOutsideCode text = filter (not . inCode . fst) (zip [1 ..] (T.lines text))
  where
    inCode number = any (`inRange` number) ranges
    ranges = outlineCodeBlocks (outline text)

-- | The lines of a text that a reader sees outside code, with their numbers.
shownLines :: Text -> [(Int, Text)]
shownLines = linesOutsideCode . visible

-- | What a reader sees of a piece of Markdown, and the same with its
-- inline code blanked ('Seen').
seen :: Text -> Seen
seen = seenOf . pure . parse

-- | 'seen', and where the lines of the Markdown are in what a reader
-- sees: for each piece of it, the place where the piece starts and the
-- line it is on, counted from 1. The places come in order.
seenWithLines :: Text -> (Seen, [(Int, Int)])
seenWithLines = seenLines . pure . parse

-- | Each inline code span, with its line.
codeSpans :: Text -> [(Int, Text)]
codeSpans text =
  [(lineOf node, content) | node <- everyNode (parse text), CODE content <- [typeOf node]]

-- | Each fenced or indented code block, with its first line.
codeBlocks :: Text -> [(Int, Text)]
codeBlocks text =
  [(lineOf node, content) | node <- everyNode (parse text), CODE_BLOCK _ content <- [typeOf node]]

-- | What the code spans and then the code blocks of a text hold.
codeTexts :: Text -> [Text]
codeTexts text = [content | CODE content <- kinds] <> [content | CODE_BLOCK _ content <- kinds]
  where
    kinds = map typeOf (everyNode (parse text))

-- | What a reader sees of a piece of Markdown: no emphasis marks, a link's label for the link.
plain :: Text -> Text
plain = T.strip . inlineText . pure . parse

stripQuotedLine :: Text -> Text
stripQuotedLine line
  | ">" `T.isPrefixOf` T.stripStart line = ""
  | otherwise = line

-- | A comment without the blocks it quotes from others ("> ..."), keeping line numbers.
ownText :: Text -> Text
ownText = T.intercalate "\n" . map stripQuotedLine . T.splitOn "\n" . T.replace "\r\n" "\n"

fieldsOf :: Node -> [(Text, Text)]
fieldsOf node = case typeOf node of
  PARAGRAPH -> paragraphFields node
  TABLE_ROW -> rowFields node
  _ -> []

-- | The fields of a paragraph, one for each line that starts with a label.
-- Its value goes on over the lines below that start with none.
paragraphFields :: Node -> [(Text, Text)]
paragraphFields = snd . foldr above ([], []) . inlineLines . childrenOf
  where
    -- from the last line up: the lines without a label go to the value of the label above them
    above line (unlabelled, found) = case lineField line of
      Just (name, value) -> ([], (name, T.strip (T.unwords (value : unlabelled))) : found)
      Nothing -> (inlineText line : unlabelled, found)

-- | Inline content cut into its lines, at each soft and each hard break.
inlineLines :: [Node] -> [[Node]]
inlineLines nodes = case break (isLineBreak . typeOf) nodes of
  (line, _ : below) -> line : inlineLines below
  (line, []) -> [line]
  where
    isLineBreak = \case
      SOFTBREAK -> True
      LINEBREAK -> True
      _ -> False

-- | The label a line starts with, in bold and with a colon in it or right
-- after it, and the rest of the line.
lineField :: [Node] -> Maybe (Text, Text)
lineField = \case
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

rowFields :: Node -> [(Text, Text)]
rowFields node = case childrenOf node of
  [a, b]
    | let name = T.strip (T.dropWhileEnd (== ':') (T.strip (inlineText (childrenOf a))))
    , usableName name
    , let value = T.strip (inlineText (childrenOf b)) ->
        [(name, value)]
  _ -> []

-- | Labelled values: @**Champion:** x@ lines, of which one paragraph may
-- hold several, and two-cell table rows @| **Champion** | x |@.
fields :: Text -> [(Text, Text)]
fields text = concatMap fieldsOf (everyNode (parse text))

textMentions :: Text -> [Text]
textMentions t =
  [ login
  | capture <- allCaptures mentionPattern t
  , login <- capture
  , not (T.null login)
  , T.last login /= '-'
  ]

-- | The logins mentioned as @\@login@ outside code.
mentions :: Text -> [Text]
mentions text = nub (concatMap textMentions [t | node <- everyNode (parse text), TEXT t <- [typeOf node]])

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
