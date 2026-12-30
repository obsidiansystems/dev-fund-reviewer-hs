-- | The HTML blocks of a comment, written in Markdown.
--
-- A team can paste its delivery report as HTML, and GitHub shows it like any
-- other. The rules of the review read Markdown, so such a block is turned
-- into the Markdown that shows the same words, links, pictures, headings,
-- lists, tables, quotes and code. Any other tag goes, and the text in it
-- stays.
module Dfreview.Markdown.Html
  ( inMarkdown
  ) where

import CMarkGFM (NodeType (..))
import Data.Char (isDigit, isSpace)
import Data.List (groupBy)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown.Node (childrenOf, lineOf, parse, typeOf)
import Dfreview.Markdown.Tags (attributeOf, blockTags, cellTags, codeTags, headingLevels, openingMark, paired, recordingTags, struckTags, tableParts)
import Dfreview.Regex (Regex, regex, replaceAll)
import Dfreview.Text (oneLine)
import Network.URI (escapeURIString)
import Text.HTML.TagSoup (Attribute, Tag (..), canonicalizeTags, isTagClose, isTagOpen, isTagOpenName, parseTags)
import Text.HTML.TagSoup.Tree (TagTree (..), flattenTree, tagTree)
import Text.Read (readMaybe)

-- | A text whose HTML blocks are written in Markdown, with a blank line
-- before and after each. A text without one stays as it is, and so do the
-- tags inside a line of Markdown and a block in a list or in a quote.
inMarkdown :: Text -> Text
inMarkdown text
  | null blocks = text
  | otherwise = T.intercalate "\n" (rewritten 1 blocks (T.splitOn "\n" lfText))
  where
    -- cmark-gfm ends a line at a lone CR too
    lfText = T.replace "\r" "\n" (T.replace "\r\n" "\n" text)
    blocks = [(lineOf node, html) | node <- childrenOf (parse lfText), HTML_BLOCK html <- [typeOf node]]

-- | The lines of a text from the one with this number on, with the HTML
-- blocks that start on the given lines written in Markdown.
rewritten :: Int -> [(Int, Text)] -> [Text] -> [Text]
rewritten _ [] textLines = textLines
rewritten number ((start, html) : later) textLines = before <> blockLines html <> rewritten (start + size) later (drop size after)
  where
    (before, after) = splitAt (start - number) textLines
    size = length (T.lines html)

-- | The lines of an HTML block in Markdown. A block without a tag, such as a
-- comment, stays as it is, and so does one with tags nested deeper than any
-- report needs, since each level copies the text of those inside it.
blockLines :: Text -> [Text]
blockLines html
  | not (any isTag tags) || depth trees > 50 = T.lines html
  | otherwise = "" : concatMap (\block -> T.lines block <> [""]) (written trees <> emptyComments trees)
  where
    -- the marks of a template are text
    tags = canonicalizeTags (parseTags (replaceAll openingMark "&lt;" html))
    trees = tagTree (paired tags)
    isTag tag = isTagOpen tag || isTagClose tag

-- | How deep the tags of some HTML are nested.
depth :: [TagTree Text] -> Int
depth trees = maximum (0 : [1 + depth inside | TagBranch _ _ inside <- trees])

-- | What a tag or a text comes to in Markdown.
data Piece
  = -- | Words of a paragraph.
    Words Text
  | -- | A block of its own.
    Block Text

-- | The Markdown of a piece, whichever of the two it is.
pieceText :: Piece -> Text
pieceText = \case
  Words text -> text
  Block text -> text

-- | The blocks of some HTML in Markdown. Words that follow each other are a
-- paragraph.
written :: [TagTree Text] -> [Text]
written = filter (not . T.null) . map paragraph . groupBy oneParagraph . concatMap piecesOf
  where
    paragraph = \case
      [Block text] -> T.strip text
      pieces -> replaceAll lineStart "$0\\" (T.strip (foldMap pieceText pieces))
    oneParagraph (Words _) (Words _) = True
    oneParagraph _ _ = False

-- | Some HTML in Markdown as words of one line, with the blanks at its ends.
inLine :: [TagTree Text] -> Text
inLine = foldMap (foldMap apart . piecesOf)
  where
    apart = \case
      Words text -> text
      Block text -> " " <> text <> " "

-- | What a tag with all it holds, or a text, comes to in Markdown.
piecesOf :: TagTree Text -> [Piece]
piecesOf = \case
  TagBranch name attributes inside -> elementPieces name attributes inside
  -- a tag that is never closed, as that of a picture
  TagLeaf (TagOpen name attributes) -> elementPieces name attributes []
  TagLeaf (TagText text) -> [Words (asShown (replaceAll blanks " " text))]
  TagLeaf _ -> []

-- | What an element comes to in Markdown: its name in lower case, its
-- attributes, and what it holds.
elementPieces :: Text -> [Attribute Text] -> [TagTree Text] -> [Piece]
elementPieces name attributes inside = case name of
  "br" -> [Words "\n"]
  "hr" -> [Block "---"]
  "img" | Just url <- attributeOf "src" attributes -> [Words ("!" <> markdownLink url (labelOf (fromMaybe "" (attributeOf "alt" attributes))))]
  "a"
    -- a link around a heading is a heading with the link in it
    | [TagBranch title own within] <- filter (not . isBlank) inside
    , isJust (lookup title headingLevels) ->
        elementPieces title own [TagBranch name attributes within]
    | Just url <- attributeOf "href" attributes ->
        [marked (markdownLink url) (inLine inside)]
  "b" -> bold
  "strong" -> bold
  -- a raised number is no part of the one before it
  "sup" | T.any isDigit code -> Words "^" : concatMap piecesOf inside
  "pre" -> [Block (codeBlock code)]
  "ul" -> [Block (listOf (repeat "- ") inside)]
  "ol" -> [Block (listOf [T.pack (show number) <> ". " | number <- [firstNumber attributes ..]] inside)]
  "blockquote" -> [Block (T.intercalate "\n" (map ("> " <>) (T.lines (T.intercalate "\n\n" (written inside)))))]
  "table" -> map Block (written (besideCells inside) <> tableOf (concatMap rowsOf inside))
  -- a blank line in a table or in a list ends the block, so its later rows and items stand alone
  "tr" | not (null (rowsOf itself)) -> elementPieces "table" [] [itself]
  "li" | not (null inside) -> elementPieces "ul" [] [itself]
  _
    | Just level <- lookup name headingLevels -> [Block (heading level (oneLine (inLine inside)))]
    -- code in Markdown shows no link
    | name `elem` codeTags, not (any (isTagOpenName "a") tags) -> [marked codeSpan code]
    | name `elem` recordingTags ->
        [Block (oneWord url) | Just url <- [attributeOf "src" attributes], "http" `T.isPrefixOf` url]
          <> concatMap piecesOf inside
    | name `elem` blockTags -> Block "" : map Block (written inside)
    | name `elem` struckTags -> [marked (between "~~") (inLine inside)]
    | otherwise -> concatMap piecesOf inside
  where
    -- no mark reaches over blocks
    bold
      | any isBlock held = held
      | otherwise = [marked (between "**") (foldMap pieceText held)]
    held = concatMap piecesOf inside
    isBlock = \case
      Block _ -> True
      Words _ -> False
    itself = TagBranch name attributes inside
    tags = flattenTree inside
    code = foldMap codeText tags
    codeText = \case
      TagText text -> text
      TagOpen "br" _ -> "\n"
      _ -> ""

-- | Whether a text, or a tag that is never closed, shows nothing. A tag that
-- can hold something is not looked into, since what it holds would then be
-- written twice for each link around it.
isBlank :: TagTree Text -> Bool
isBlank = \case
  TagBranch{} -> False
  leaf -> null (written [leaf])

-- | The number of the first item of a numbered list, which goes on from an
-- earlier one when a text or a code block stands between the two.
firstNumber :: [Attribute Text] -> Int
firstNumber attributes = case readMaybe . T.unpack =<< attributeOf "start" attributes of
  -- Markdown knows no number below zero or of more than nine digits
  Just number | number >= 0, number <= 1_000_000 -> number
  _ -> 1

-- | The comments in some HTML, which a reader does not see, each without its
-- words, and none of a quote, which holds no word of the author's. They stand
-- below the Markdown of their block, where REF-HIDDEN still finds them, since
-- a line that starts with one is HTML to its end, with the links in it.
emptyComments :: [TagTree Text] -> [Text]
emptyComments = concatMap $ \case
  TagLeaf (TagComment _) -> ["<!-- -->"]
  TagBranch name _ inside | name /= "blockquote" -> emptyComments inside
  _ -> []

-- | Words on one line with marks of Markdown around them. The blanks at their
-- ends go outside, since a mark stands right beside a word.
marked :: (Text -> Text) -> Text -> Piece
marked marks text = Words (T.takeWhile isSpace text <> marks (oneLine text) <> T.takeWhileEnd isSpace text)

-- | A text between two marks, and nothing for no text.
between :: Text -> Text -> Text
between mark text
  | T.null text = ""
  | otherwise = mark <> text <> mark

-- | A heading of this level, and nothing for no text, since an empty one
-- would still end the section before it.
heading :: Int -> Text -> Text
heading level text
  | T.null text = ""
  | otherwise = T.replicate level "#" <> " " <> text

-- | A link to an address, with this label.
markdownLink :: Text -> Text -> Text
markdownLink url label = "[" <> label <> "](" <> oneWord url <> ")"

-- | An address as one word, with the codes of the signs that would end it in
-- Markdown or start a tag or code, so that nothing in it is read as words.
oneWord :: Text -> Text
oneWord = T.pack . escapeURIString (\c -> not (isSpace c) && c `notElem` ("<>()\\`" :: String)) . T.unpack

-- | The alternative text of a picture as the label of one in Markdown.
labelOf :: Text -> Text
labelOf = T.replace "[" "&lbrack;" . T.replace "]" "&rbrack;" . asShown . oneLine

-- | A text in which no sign has a meaning in Markdown that would hide words,
-- which GitHub shows as they are: none starts a tag, a quote or code, makes a
-- picture of a link after it, or takes the meaning from a mark after it. The
-- codes are those with a name, since a bare address leaves out only such a one
-- at its end.
asShown :: Text -> Text
asShown =
  replaceAll pictureSign "&excl;"
    . replaceAll targetStart "]&lpar;"
    . T.replace "`" "&grave;"
    . T.replace "\\" "&bsol;"
    . replaceAll quoteStart "$1&gt;"
    . replaceAll tagStart "&lt;"

-- | Code inside a line, between more backquotes than it holds in a row.
codeSpan :: Text -> Text
codeSpan code
  | T.any (== '`') code = between (backquotes 2 code) (" " <> code <> " ")
  | otherwise = between "`" code

-- | A block of code, between more backquotes than it holds in a row.
codeBlock :: Text -> Text
codeBlock code = T.intercalate "\n" [fence, T.dropAround (== '\n') code, fence]
  where
    fence = backquotes 3 code

-- | More backquotes than a text holds in a row, and at least this many.
backquotes :: Int -> Text -> Text
backquotes atLeast code = T.replicate (maximum (atLeast : [T.length run + 1 | run <- T.split (/= '`') code])) "`"

-- | A list with these marks. The lines below the first of an item are
-- indented to it, and a blank line keeps its blocks apart, but a list in it
-- stands right below its words. What stands in the list beside its items, as
-- a nested list does in some texts, is an item too.
listOf :: [Text] -> [TagTree Text] -> Text
listOf marks inside = T.intercalate "\n" (zipWith item marks (filter (not . T.null) (map held inside)))
  where
    held = \case
      TagBranch "li" _ blocks -> together (written blocks)
      other -> together (written [other])
    together = T.dropWhile (== '\n') . foldMap (\block -> (if startsList block then "\n" else "\n\n") <> block)
    -- only a list with one of these marks can follow words without a blank line
    startsList block = any (`T.isPrefixOf` block) ["- ", "1. "]
    item mark text = mark <> T.replace "\n" ("\n" <> T.replicate (T.length mark) " ") text

-- | The rows of a table, or of its head, body or foot, each with its cells.
rowsOf :: TagTree Text -> [[Text]]
rowsOf = \case
  TagBranch "tr" _ inside
    | cells@(_ : _) <- [T.replace "|" "\\|" (oneLine (inLine cell)) | TagBranch name _ cell <- inside, name `elem` cellTags] -> [cells]
  TagBranch name _ inside | name `elem` tableParts -> concatMap rowsOf inside
  _ -> []

-- | What a table holds beside its cells, such as its caption, or words after
-- a cell that is closed twice.
besideCells :: [TagTree Text] -> [TagTree Text]
besideCells = concatMap $ \case
  TagBranch name _ inside
    | name `elem` cellTags -> []
    | name `elem` ("tr" : tableParts) -> besideCells inside
  tree -> [tree]

-- | A table of these rows, the first of which is its header, and none
-- without rows. The header is as long as the longest row, since GitHub shows
-- no cell beyond it.
tableOf :: [[Text]] -> [Text]
tableOf = \case
  [] -> []
  header : rows -> [T.intercalate "\n" (map row (padded : map (const "---") padded : rows))]
    where
      row cells = "| " <> T.intercalate " | " cells <> " |"
      padded = take (maximum (map length (header : rows))) (header <> repeat "")

-- | Where a text could start a tag, a comment or an address in Markdown, also
-- one that goes on in the text after it.
tagStart :: Regex
tagStart = regex "<(?=[A-Za-z/!?]|\\z)"

-- | Where a text could start a quote in Markdown, whose words are not its
-- author's own, and the sign after a bare address, which would take it in.
quoteStart :: Regex
quoteStart = regex "(^\\s*|(?:https?://|www\\.)[^\\s<>]*)>"

-- | Where a text could start the address of a link in Markdown, which would
-- take in a link that stands after the text.
targetStart :: Regex
targetStart = regex "\\]\\((?=\\s*\\z)"

-- | The sign that makes a picture of a link when it stands right before one.
pictureSign :: Regex
pictureSign = regex "!\\z"

-- | Where a line of words could start a block of code, which would take in the
-- rest of the comment, or the address of a reference, which nobody sees.
lineStart :: Regex
lineStart = regex "^ *(?=~{3}|\\[[^\\]]*\\]:)"

-- | The blanks that HTML shows as one.
blanks :: Regex
blanks = regex "[ \\t\\r\\n\\f]+"
