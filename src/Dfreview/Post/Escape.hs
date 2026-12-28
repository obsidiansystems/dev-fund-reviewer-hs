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
  , defuseLinks
  , oneLine
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown (shownChars)
import Dfreview.Regex qualified as R (Regex, located, regex, regexI, replaceAll)
import Dfreview.Text (code, cut)

-- | Text that came from a submission: shown as text, never as Markdown,
-- links, mentions or HTML, cut to at most @max@ characters. The characters
-- a reader does not see go first, before the escaping adds its own.
plain :: Int -> Text -> Text
plain maxLen text = safeText (cut maxLen (oneLine (shownChars text)))

-- | A sentence of the model, cut to at most @max@ characters. What it put in
-- single backquotes, such as a name or a command, is shown as code, and the
-- rest is 'plain'.
prose :: Int -> Text -> Text
prose maxLen raw = go 0 (R.located codeSpan text)
  where
    text = cut maxLen (oneLine (shownChars raw))
    go at [] = safeText (T.drop at text)
    go at ((from, shown, _) : rest) =
      safeText (T.take (from - at) (T.drop at text))
        <> shown
        <> go (from + T.length shown) rest

-- | A span in single backquotes, in which GitHub reads no link, mention or
-- HTML. A run of two or more opens and closes nothing.
codeSpan :: R.Regex
codeSpan = R.regex "(?<!`)`[^`]+`(?!`)"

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
