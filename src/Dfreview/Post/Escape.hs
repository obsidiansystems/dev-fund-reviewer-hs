-- | Text a submission or the model wrote, shown safely as Markdown: text
-- never renders as a heading, a link, a mention or HTML, it keeps no
-- character a reader does not see, and a span the model put in single
-- backquotes is shown as code.
--
-- Everything else in a comment is the bot's own words, which never need
-- escaping. 'plain' and 'prose' cut to a length and mark what was cut.
module Dfreview.Post.Escape
  ( plain
  , prose
  , codeOf
  , escapedRun
  , defuseLinks
  , oneLine
  ) where

import Data.Char (isAlphaNum)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown (isHiddenChar)
import Dfreview.Regex qualified as R (regex, regexI, replaceAll)
import Dfreview.Text (code, cut)

-- | Text that came from a submission: shown as text, never as Markdown,
-- links, mentions or HTML, cut to at most @max@ characters.
plain :: Int -> Text -> Text
plain maxLen text = safeText (cut maxLen (oneLine (shownChars text)))

-- | A sentence of the model. A span it put in single backquotes, holding
-- only a name (letters, digits and @_ . / : - @#@), is shown as code, and
-- the rest is 'plain'. A span the cut goes into is text up to the cut.
prose :: Int -> Text -> Text
prose maxLen raw = case spans text of
  [] -> plain maxLen text
  _ -> go 0 (spans text)
  where
    text = shownChars raw
    go at [] = safeText (T.drop at text)
    go at ((from, to) : rest) =
      safeText (T.take (from - at) (T.drop at text))
        <> codeWord (T.take (to - from - 2) (T.drop (from + 1) text))
        <> go to rest
    codeWord word
      | T.length word <= 60 && T.all ok word = "`" <> T.replace "`" "'" word <> "`"
      | otherwise = safeText ("`" <> word <> "`")
    ok c = isAlphaNum c || c `elem` ("_./:@#-" :: String)

-- | The spans between single backquotes, as positions in the text. A run
-- of two or more backquotes opens and closes nothing, and a span holds no
-- backquote.
spans :: Text -> [(Int, Int)]
spans text = go 0 Nothing [] (T.unpack text)
  where
    go _ Nothing out [] = reverse out
    go at (Just open) out [] = reverse ((open, at) : out)
    go at open out (c : rest)
      | c /= '`' = go (at + 1) open out rest
      | Just from <- open = go (at + 1) Nothing ((from, at + 1) : out) rest
      | otherwise = go (at + 1) (Just at) out rest

-- | The characters of a text shown as text: each one that Markdown, a
-- link, a mention or HTML would read is escaped or broken. A run of one
-- blank line in a submission's text stays a run of one: 'plain' cuts, it
-- does not reflow.
escaped :: Text -> Text
escaped = T.replace "\n" " " . htmlEscape . entity . slashEscape

-- | The same escaping, with the things GitHub links without Markdown syntax
-- broken too: a mention, an issue number or reference, and a bare address
-- or issue path.
safeText :: Text -> Text
safeText = defuseLinks . escaped

-- | Backslashes first, then the characters of emphasis, lists, headings,
-- tables and quotes. A number sign a digit follows is escaped too: an
-- escaped one GitHub still links, so a zero-width space keeps it apart.
slashEscape :: Text -> Text
slashEscape = T.concatMap mark
  where
    mark '\\' = "\\\\"
    mark '`' = "\\`"
    mark '*' = "\\*"
    mark '_' = "\\_"
    mark '{' = "\\{"
    mark '}' = "\\}"
    mark '[' = "\\["
    mark ']' = "\\]"
    mark '(' = "\\("
    mark ')' = "\\)"
    mark '#' = "\\#"
    mark '|' = "\\|"
    mark '~' = "\\~"
    mark '!' = "\\!"
    mark c = T.singleton c

-- | An "&" as an entity would read: as its own entity.
entity :: Text -> Text
entity text = case T.breakOn "&" text of
  (before, rest)
    | T.null rest -> before
    | otherwise -> before <> "&amp;" <> entity (T.drop 1 rest)

-- | The two characters that would open or close an HTML tag.
htmlEscape :: Text -> Text
htmlEscape = T.replace "<" "&lt;" . T.replace ">" "&gt;"

-- | A run of one blank line in a submission's text, as 'oneLine' leaves
-- it, is no paragraph break: the renderer writes its own.
oneLine :: Text -> Text
oneLine = T.unwords . T.words

-- | A text without the characters a reader does not see, such as a
-- zero-width space or a right-to-left override, which could hide words or
-- show them in another order than the checks read them. They go before
-- the escaping adds its own.
shownChars :: Text -> Text
shownChars = T.filter (not . isHiddenChar)

-- | Text from outside shown as inline code, without the characters a
-- reader does not see.
codeOf :: Text -> Text
codeOf = code . shownChars

-- | The mark of an @\@mention@ broken: a zero-width joiner between the
-- sign and the name, which GitHub does not read as a mention.
atMark :: Text
atMark = "@\x200d"

-- | A "#" kept apart from a number, which GitHub links to an issue.
hashMark :: Text
hashMark = "#\x200b"

-- | Every @\@@ of a text that came from a submission or the model, with a
-- zero-width joiner after it, so that GitHub reads neither a mention nor
-- an email address there.
safeAt :: Text -> Text
safeAt = T.replace "@" atMark

-- | A bare address GitHub would link, written with a zero-width space
-- after its scheme or its "www".
urlMark :: Text -> Text
urlMark = T.replace "://" ":\x200b//" . T.replace "www." "www\x200b."

-- | Break the things GitHub links on its own in already escaped text: a
-- mention or an email address, an issue number or @GH-@ reference, a bare
-- address, and the path of an issue, a pull request or a discussion, which
-- needs no scheme. GitHub reads references and paths in any letter case.
-- 'safeText' applies this after the escaping.
defuseLinks :: Text -> Text
defuseLinks = urlMark . safeAt . safePath . safeRef . safeHash
  where
    safeHash = R.replaceAll (R.regex "#(?=\\d)") hashMark
    safeRef = R.replaceAll (R.regexI "\\b(GH)-(?=\\d)") "$1-\x200b"
    safePath = R.replaceAll (R.regexI "/(issues|pull|discussions)/(?=\\d)") "/$1\x200b/"

-- | Everything a submission wrote, escaped, with mentions, issue numbers
-- and bare addresses broken too. The renderer uses this through 'plain';
-- it is the same text with the links GitHub makes on its own defused.
escapedRun :: Text -> Text
escapedRun = safeText . oneLine
