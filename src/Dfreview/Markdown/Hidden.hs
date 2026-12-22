-- | What a text holds that a reader does not see, and the view without it.
--
-- REF-HIDDEN reports each HTML comment and each invisible character with
-- its line, never with the words it hides. The model is shown 'visible':
-- the same text with those spans blanked and the line numbers kept.
module Dfreview.Markdown.Hidden
  ( Hidden (..)
  , hidden
  , visible
  , isHiddenChar
  ) where

import CMarkGFM (NodeType (..))
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown.Node (Node, everyNode, lineOf, parse, typeOf)

-- | Text a reader does not see.
data Hidden = Hidden {hiddenLine :: Int, hiddenWhat :: Text}
  deriving stock (Eq, Show)

-- | HTML comments, and zero-width, bidirectional-control and Unicode tag characters.
hidden :: Text -> [Hidden]
hidden text = sortOn hiddenLine (commentHiddens <> characterHiddens)
  where
    comments = allComments text
    commentHiddens =
      [ Hidden{hiddenLine = lineAt text from, hiddenWhat = if closed then "an HTML comment" else "an unclosed HTML comment"}
      | (from, _, closed) <- comments
      ]
    characterHiddens =
      [ Hidden{hiddenLine = lineAt text offset, hiddenWhat = what}
      | (offset, c) <- zip [0 ..] (T.unpack text)
      , Just what <- [invisibleWhat c]
      , not (any (inside offset) comments)
      ]
    inside offset (from, to, _) = offset >= from && offset < to

-- | The text with what 'hidden' finds blanked out, keeping line numbers. Models are shown only this.
visible :: Text -> Text
visible text = T.filter (not . isHiddenChar) (blank text (sortOn first (allComments text)))
  where
    first (from, _, _) = from
    blank raw spans = go 0 raw spans
      where
        go _ rest [] = rest
        go consumed rest ((from, to, _) : more) =
          let keep = max 0 (from - consumed)
              spanText = T.take (max 0 (to - from)) (T.drop keep rest)
           in T.take keep rest
                <> T.filter (== '\n') spanText
                <> go to (T.drop (keep + T.length spanText) rest) more

-- | Whether a character is one a reader does not see. Line endings and tabs stay.
isHiddenChar :: Char -> Bool
isHiddenChar c = case invisibleWhat c of
  Nothing -> False
  Just _ -> True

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

htmlTextOf :: Node -> Maybe Text
htmlTextOf node = case typeOf node of
  HTML_BLOCK value -> Just value
  HTML_INLINE value -> Just value
  _ -> Nothing

-- | Every HTML comment in the text, with its character range and whether it
-- is closed. A comment left open runs to the end.
allComments :: Text -> [(Int, Int, Bool)]
allComments text =
  [ (start + from, start + from + T.length spanText, closed)
  | node <- everyNode (parse text)
  , Just html <- [htmlTextOf node]
  , let start = nodeStart text node html
  , (from, spanText, closed) <- commentSpans html
  ]

-- | The comments of one text, with their offsets in it.
commentSpans :: Text -> [(Int, Text, Bool)]
commentSpans text = go 0 text
  where
    go offset rest = case T.breakOn "<!--" rest of
      (_, after) | T.null after -> []
      (before, after) ->
        let start = offset + T.length before
            (inside, close) = T.breakOn "-->" (T.drop 4 after)
         in if T.null close
              then [(start, after, False)]
              else
                ( start
                , "<!--" <> inside <> "-->"
                , True
                )
                  : go (start + 7 + T.length inside) (T.drop 3 close)

-- | The character offset where an HTML node's text starts. It is found from
-- the node's line, because cmark-gfm counts columns in bytes and this file
-- counts characters.
nodeStart :: Text -> Node -> Text -> Int
nodeStart text node html =
  let from = lineOffset text (lineOf node)
      (needle, within) = case commentSpans html of
        (offset, spanText, _) : _ -> (spanText, offset)
        [] -> (html, 0)
      (before, rest) = T.breakOn needle (T.drop from text)
   in if T.null rest then from else from + T.length before - within

lineOffset :: Text -> Int -> Int
lineOffset text line = sum [T.length part + 1 | part <- take (max 0 (line - 1)) (T.splitOn "\n" text)]

lineAt :: Text -> Int -> Int
lineAt text offset = 1 + T.count "\n" (T.take offset text)
