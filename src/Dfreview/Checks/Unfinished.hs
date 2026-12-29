-- | MS-DELIVERY: the lines of the delivery report that are still to be
-- filled in. Each becomes a minor finding that quotes the words that say so.
module Dfreview.Checks.Unfinished (unfinishedLines, unfinishedChecks) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..), lineFinding)
import Dfreview.Markdown (Seen (..), linesOutsideCode, ownText, seen, visible)
import Dfreview.Regex (Regex, matches, regex, replaceAll)
import Dfreview.Spec.Sentences (sentencesAt)
import Dfreview.Text (cut)
import Dfreview.Types.Check (Check (..), Severity (..))
import Dfreview.Types.Milestone (Context (..), ReportComment (..))

-- | The lines of a delivery comment where TODO, TBD, TBA or a mark of a
-- template stands in the place of the content, each with its number and the
-- sentences that hold it. Code, what the comment quotes from others and what
-- a reader does not see are left out.
unfinishedLines :: Text -> [(Int, Text)]
unfinishedLines body =
  [ (number, T.unwords open)
  | (number, line) <- linesOutsideCode (visible (ownText body))
  , let open = openSentences line
  , not (null open)
  ]

-- | The sentences of a line that hold such a word outside inline code, as a
-- reader sees them. The line is read without the blanks before it, which
-- would make code of a nested list's item, and with the marks of a template
-- as text, since GitHub takes one such as "<TBD>" for an HTML tag and hides it.
openSentences :: Text -> [Text]
openSentences line =
  [ sentence
  | (place, sentence) <- sentencesAt shown
  , matches unfilled (T.take (T.length sentence) (T.drop place (seenMasked shown)))
  ]
  where
    shown = seen (replaceAll openingMark "&lt;" (T.strip line))

-- | The words that stand after the "<" in a mark of a template.
markWords :: Text
markWords = "(?:FILL|TODO|TBD|TBA)\\b"

-- | The "<" of a mark that can open an HTML tag: the one before one of these
-- words, with a backslash or without, and the third of "<<<".
openingMark :: Regex
openingMark = regex ("\\\\?<(?=" <> markWords <> ")|(?<=<<)<")

-- | One of the words at the start of a sentence, a table cell or a bracket,
-- or after a colon or a dash. It is no such word as a part of a name or of a
-- list of words, as in "TODO.md" and "TODO, FIXME and HACK". Nor is TODO
-- before another word, as in "TODO app", but "TBD by August" is one. So are
-- the marks of a template: "FILL:" in such a place, and anywhere "<<<" or a
-- "<" before one of 'markWords', as in "<TBD>" and "<FILL IN: the date>".
unfilled :: Regex
unfilled = regex ("(?:^|[|\\[(:]|\\s[—–-])\\s*(?:(?:TODO(?!\\s+\\w)|TBD|TBA)(?!\\w|[./-]\\w|,)|FILL(?: IN)?:)|<(?:<<|" <> markWords <> ")")

-- | A minor finding for each such line of every delivery comment.
unfinishedChecks :: CheckInput -> [Check]
unfinishedChecks input =
  [ (lineFinding (inputRules input) "MS-DELIVERY" comment number (" is still to be filled in: \"" <> cut 200 open <> "\".")){checkSeverity = Minor}
  | comment <- contextDelivery (inputContext input)
  , (number, open) <- unfinishedLines (reportBody comment)
  ]
