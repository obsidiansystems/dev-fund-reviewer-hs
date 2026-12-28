-- | What a text holds that a reader does not see, and the view without it.
--
-- REF-HIDDEN reports each HTML comment and the invisible characters that
-- 'invisibleWhat' names, with their lines, never with the words they hide.
-- The model is shown 'visible': the same text with each CRLF made LF, the
-- comments and every invisible character taken out and the line numbers
-- kept. Code and logs, where GitHub shows an HTML comment, go through
-- 'shownChars' only. 'shownFile' picks one of the two by the path of a file.
module Dfreview.Markdown.Hidden
  ( Hidden (..)
  , hidden
  , visible
  , isHiddenChar
  , shownChars
  , shownFile
  , renderedPath
  , markdownPath
  , htmlTextOf
  ) where

import CMarkGFM (NodeType (..))
import Data.Char (GeneralCategory (..), generalCategory, isAscii, isSymbol)
import Data.Ix (inRange)
import Data.List (find, intercalate, isPrefixOf, mapAccumL, sortOn)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown.Node (Node, everyNode, lineOf, parse, typeOf)

-- | Text a reader does not see.
data Hidden = Hidden {hiddenLine :: Int, hiddenWhat :: Text}
  deriving stock (Eq, Show)

-- | HTML comments, and zero-width, bidirectional-control and Unicode tag
-- characters, in a text without CRLF. The joiner of a composed emoji is a
-- part of what a reader sees, and is left out.
hidden :: Text -> [Hidden]
hidden text = sortOn hiddenLine (commentHiddens <> characterHiddens)
  where
    comments = allComments text
    commentHiddens =
      [ Hidden{hiddenLine = lineAt text from, hiddenWhat = if closed then "an HTML comment" else "an unclosed HTML comment"}
      | Comment{commentLines = (from, _) : _, commentClosed = closed} <- comments
      ]
    characterHiddens =
      [ Hidden{hiddenLine = lineAt text offset, hiddenWhat = what}
      | (offset, c) <- zip [0 ..] (T.unpack text)
      , Just what <- [invisibleWhat c]
      , not (any (any (inside offset) . commentLines) comments)
      , not (c == '\x200D' && joinsPictographs (T.take offset text) (T.drop (offset + 1) text))
      ]
    inside offset (from, to) = offset >= from && offset < to

-- | Whether a joiner between two texts composes an emoji: a pictograph, a
-- symbol outside ASCII, stands on both sides of it. The one before can be a
-- skin tone, or have a variation selector after it.
joinsPictographs :: Text -> Text -> Bool
joinsPictographs before after = pictograph (T.takeEnd 1 (T.dropWhileEnd (== '\xFE0F') before)) && pictograph (T.take 1 after)
  where
    pictograph = T.any (\c -> isSymbol c && not (isAscii c))

-- | The text with each CRLF made LF, without its HTML comments and the
-- characters 'shownChars' leaves out, keeping line numbers. The model reads
-- Markdown only through this.
visible :: Text -> Text
visible text = shownChars (T.concat (outside 0 lfText (concatMap commentLines (allComments lfText))))
  where
    lfText = T.replace "\r\n" "\n" text
    outside _ rest [] = [rest]
    outside at rest ((from, to) : more) = T.take (from - at) rest : outside to (T.drop (to - at) rest) more

-- | Whether a character is one a reader does not see: one that REF-HIDDEN
-- names, any other format character, or one of 'unseenRanges'. Line endings
-- and tabs stay.
isHiddenChar :: Char -> Bool
isHiddenChar c
  -- printable ASCII first, since a search asks this of every character of the code
  | c >= ' ' && c <= '~' = False
  | otherwise = isJust (invisibleWhat c) || generalCategory c == Format || any (`inRange` c) unseenRanges

-- | The other characters that show nothing: the C1 control characters, and
-- what Unicode calls default-ignorable, such as variation selectors and
-- Hangul fillers. REF-HIDDEN names no variation selector, since an ordinary
-- emoji holds one.
unseenRanges :: [(Char, Char)]
unseenRanges =
  [ ('\x0080', '\x009F')
  , ('\x034F', '\x034F')
  , ('\x115F', '\x1160')
  , ('\x17B4', '\x17B5')
  , ('\x180B', '\x180F')
  , ('\x2065', '\x2065')
  , ('\x3164', '\x3164')
  , ('\xFE00', '\xFE0F')
  , ('\xFFA0', '\xFFA0')
  , ('\xFFF0', '\xFFF8')
  , ('\xE0000', '\xE0FFF')
  ]

-- | A text without the characters a reader does not see, such as a
-- zero-width space or a right-to-left override, which could hide words or
-- show them in another order than the checks read them.
shownChars :: Text -> Text
shownChars = T.filter (not . isHiddenChar)

-- | A file of a repository, by its path, as GitHub shows it: a Markdown file
-- without its hidden text, and any other file with its HTML comments, which
-- GitHub shows in code, but without the characters a reader does not see.
shownFile :: Text -> Text -> Text
shownFile path = if markdownPath path then visible else shownChars

-- | Whether a path names a file that GitHub renders as a page.
renderedPath :: Text -> Bool
renderedPath = endsIn renderedEndings

-- | The endings, in lower case, of the files GitHub renders as a page, as
-- its github/markup lists them: Markdown first, then the other formats.
renderedEndings :: [Text]
renderedEndings =
  markdownEndings
    <> [".rst", ".adoc", ".asciidoc", ".asc", ".org", ".textile", ".rdoc", ".creole", ".mediawiki", ".wiki", ".pod"]

-- | The endings of the files GitHub renders as Markdown.
markdownEndings :: [Text]
markdownEndings = [".md", ".markdown", ".mdown", ".mdwn", ".mkd", ".mkdn", ".mdx", ".litcoffee"]

-- | Whether a path names a file that GitHub renders as Markdown, which it
-- shows without its HTML comments.
markdownPath :: Text -> Bool
markdownPath = endsIn markdownEndings

-- | Whether a path ends in one of these, in any letter case.
endsIn :: [Text] -> Text -> Bool
endsIn endings path = any (`T.isSuffixOf` T.toLower path) endings

-- | What REF-HIDDEN calls an invisible character that it reports.
invisibleWhat :: Char -> Maybe Text
invisibleWhat c
  | c == '\x00AD' = Just "a soft hyphen"
  | c == '\x061C' = Just "an Arabic letter mark"
  | c == '\x180E' = Just "a Mongolian vowel separator"
  | c == '\x200B' = Just "a zero-width space"
  | c == '\x200C' = Just "a zero-width non-joiner"
  | c == '\x200D' = Just "a zero-width joiner"
  | c == '\x200E' = Just "a left-to-right mark"
  | c == '\x200F' = Just "a right-to-left mark"
  | c >= '\x202A' && c <= '\x202E' = Just "a bidirectional control"
  | c == '\x2060' = Just "a word joiner"
  | c >= '\x2061' && c <= '\x2064' = Just "an invisible operator"
  | c >= '\x2066' && c <= '\x2069' = Just "a bidirectional control"
  | c == '\xFEFF' = Just "a byte-order mark"
  | c >= '\xE0000' && c <= '\xE007F' = Just "a Unicode tag character"
  | isControl c = Just "a control character"
  | otherwise = Nothing
  where
    isControl value = (value < '\x20' || value == '\x7F') && value `notElem` ['\t', '\n', '\r']

-- | The HTML a node holds, as the text writes it: a block, or one tag or
-- comment inside a line.
htmlTextOf :: Node -> Maybe Text
htmlTextOf node = case typeOf node of
  HTML_BLOCK value -> Just value
  HTML_INLINE value -> Just value
  _ -> Nothing

-- | An HTML comment of a text.
data Comment = Comment
  { commentLines :: [(Int, Int)]
  -- ^ The character range of each of its lines.
  , commentClosed :: Bool
  }

-- | Every HTML comment in a text without CRLF. A comment left open runs to
-- the end of its node.
allComments :: Text -> [Comment]
allComments given
  -- parsing is slow, and a search asks this of every Markdown file
  | not ("<!--" `T.isInfixOf` given) = []
  | otherwise = snd (mapAccumL place 0 comments)
  where
    -- cmark-gfm ends a line at a lone CR too, reads a NUL character as
    -- U+FFFD and gives a comment LF line ends
    text = T.replace "\0" "\xFFFD" (T.replace "\r" "\n" given)
    comments =
      [ (lineOffset text (lineOf node), comment, closed)
      | node <- everyNode (parse text)
      , Just html <- [htmlTextOf node]
      , (comment, closed) <- commentsIn html
      ]
    -- each is looked for after the one before it, since a line can hold the same comment twice
    place past (start, comment, closed) =
      let ranges = commentRanges text (max past start) comment
       in (maximum (past : map snd ranges), Comment{commentLines = ranges, commentClosed = closed})

-- | The comments of an HTML node's text, each with whether it is closed.
commentsIn :: Text -> [(Text, Bool)]
commentsIn html
  | T.null comment = []
  | T.null close = [(comment, False)]
  | otherwise = ("<!--" <> inside <> "-->", True) : commentsIn (T.drop 3 close)
  where
    (_, comment) = T.breakOn "<!--" html
    (inside, close) = T.breakOn "-->" (T.drop 4 comment)

-- | The character range of each line of a comment that starts at this
-- offset or after it. The comment is looked for, because cmark-gfm counts
-- columns in bytes and gives a later line without what stands before it in
-- a block quote, a list item or an indented paragraph. Code before it that
-- shows the same comment can be taken for it, and the model then reads no
-- word that a reader does not see. A comment that fits no place has no
-- range, so it is neither blanked nor reported; no text is known that
-- gives one.
commentRanges :: Text -> Int -> Text -> [(Int, Int)]
commentRanges text from comment = foldMap ranges (find fits places)
  where
    -- where a comment starts, and each line of the text from there beside the comment's own line
    places =
      [ (from + T.length before, zip (T.splitOn "\n" rest) (T.splitOn "\n" comment))
      | (before, rest) <- T.breakOnAll "<!--" (T.drop from text)
      ]
    -- strings, since comparing them stops at the first character that differs
    fits (_, pairs) = intercalate "\n" (map (uncurry spelled) pairs) `isPrefixOf` intercalate "\n" (map (T.unpack . bare . fst) pairs)
    ranges (start, pairs) = zipWith range (scanl (\at (line, _) -> at + T.length line + 1) start pairs) pairs
    range at (line, part) =
      let start = at + T.length line - T.length (bare line)
       in (max at (start + T.length (bare part) - T.length part), start + length (spelled line part))

-- | The words of a comment's line as the line of the text spells them. In a
-- table and right before one, cmark-gfm gives an escaped pipe without its
-- backslash.
spelled :: Text -> Text -> String
spelled line part = go (T.unpack (bare line)) (T.unpack (bare part))
  where
    go ('\\' : source) words'@('|' : _) = '\\' : go source words'
    go (_ : source) (c : words') = c : go source words'
    go _ words' = words'

-- | A line without the quote marks and the indentation it starts with.
bare :: Text -> Text
bare = T.dropWhile (`elem` ['>', ' ', '\t'])

lineOffset :: Text -> Int -> Int
lineOffset text line = sum [T.length part + 1 | part <- take (max 0 (line - 1)) (T.splitOn "\n" text)]

lineAt :: Text -> Int -> Int
lineAt text offset = 1 + T.count "\n" (T.take offset text)
