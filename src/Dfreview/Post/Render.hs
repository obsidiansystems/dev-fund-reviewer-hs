-- | The comment the bot posts: the body under the marker and the state
-- line. The sections are in 'Dfreview.Post.Render.Header',
-- 'Dfreview.Post.Render.Notices', 'Dfreview.Post.Render.Summary',
-- 'Dfreview.Post.Render.Gates', 'Dfreview.Post.Render.Evidence',
-- 'Dfreview.Post.Render.Criteria', 'Dfreview.Post.Render.Checks',
-- 'Dfreview.Post.Render.Runs' and 'Dfreview.Post.Render.Quotes'; this
-- module puts them together, adds the footer, and keeps the whole to a
-- comment's size.
module Dfreview.Post.Render
  ( renderComment
  , fitComment
  , fullComment
  , cutToFit
  , maxChars
  , fits
  ) where

import Data.List (dropWhileEnd)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Recheck (Rechecked)
import Dfreview.Post.Render.Checks (findingsSection)
import Dfreview.Post.Render.Criteria (criteriaSection)
import Dfreview.Post.Render.Evidence (evidenceSection)
import Dfreview.Post.Render.Gates (gates)
import Dfreview.Post.Render.Header (header)
import Dfreview.Post.Render.Notices (notices)
import Dfreview.Post.Render.Quotes (quotesSection)
import Dfreview.Post.Render.Runs (runArtifact, runsSection)
import Dfreview.Post.Render.Summary (summary)
import Dfreview.Types.Run (RunInfo)
import Dfreview.Types.Writes (StartArtifact (..))

-- | The most characters a comment takes, below GitHub's own.
maxChars :: Int
maxChars = 64_000

-- | Whether a comment fits a GitHub comment.
fits :: Text -> Bool
fits body = T.length body < maxChars

-- | The comment's body, without the marker and the state line, which the
-- state's own writer puts around it.
renderComment :: ReviewData -> Rechecked -> Text
renderComment review rechecked = joinBlocks (header review <> notices review <> summary review rechecked <> sections <> ["", footer])
  where
    issue = startIssue (reviewStart review)
    sections =
      gates issue review
        <> evidenceSection issue review rechecked
        <> criteriaSection issue review rechecked
        <> findingsSection review
        <> runsSection issue review rechecked
        <> quotesSection review rechecked

-- | How to mark a line wrong.
footer :: Text
footer = "<sub>To mark a line wrong, comment `/wrong <id> [reason]` on this issue.</sub>"

-- | The lines of a comment as one text. A heading and a fold get a blank
-- line on both sides, so that Markdown reads each as a block of its own,
-- and a run of blank lines becomes one.
joinBlocks :: [Text] -> Text
joinBlocks = T.intercalate "\n" . trimBlank . collapse . concatMap spaced
  where
    spaced line
      | any (`T.isPrefixOf` line) ["#", "<details>", "</details>"] = ["", line, ""]
      | otherwise = [line]
    collapse (a : b : rest)
      | T.null a && T.null b = collapse (b : rest)
      | otherwise = a : collapse (b : rest)
    collapse rest = rest
    trimBlank = dropWhile T.null . reverse . dropWhile T.null . reverse

-- | The comment the verify job posts, its marker and state line included:
-- the whole one, cut by 'cutWith' when it is too long for a comment.
fitComment :: RunInfo -> Text -> Text
fitComment run = cutWith (fullNote run)

-- | The bot comment with the lines a start gives it, cut by 'cutWith' when
-- they make it too long for a comment.
cutToFit :: Text -> Text
cutToFit = cutWith cutNote

-- | A whole comment as it is or, when it is too long for a comment, cut
-- before the footer with this note, which says that it was cut and where
-- it is kept whole. Its first lines stay, so the marker, the state line, a
-- status line under it and the summary do, and a reader still sees how the
-- criteria were judged. An open code fence and an open @details@ fold are
-- closed first, and the footer stays.
cutWith :: Text -> Text -> Text
cutWith note whole
  | fits whole = whole
  | otherwise = T.intercalate "\n" (kept <> closed <> ["", note, ""] <> suffix)
  where
    allLines = T.splitOn "\n" whole
    (prefix, suffix) = breakAtTail allLines
    kept = withoutBareEnd (takeWithin (budget note suffix) prefix)
    closed = closeOpen kept

-- | What the verify job keeps as @full.md@: a comment that 'fitComment'
-- cuts, whole. A comment that fits is posted whole, so no file keeps it
-- again.
fullComment :: Text -> Maybe Text
fullComment whole
  | fits whole = Nothing
  | otherwise = Just whole

-- | The line a cut comment carries. It names the file the verify job keeps
-- the comment whole in, @full.md@ of the run folder, and in GitHub Actions
-- links the run whose artifacts hold that file.
fullNote :: RunInfo -> Text
fullNote run = "_Cut to fit a comment. The full report is `full.md` in " <> place <> "._"
  where
    place = fromMaybe "the run folder" (runArtifact run "dfreview-final")

-- | The line a comment carries that a start cut. The review in it is an
-- earlier run's, whose artifacts keep it whole.
cutNote :: Text
cutNote = "_Cut to fit a comment. The full report is in the artifacts of the run that posted the review._"

-- | The room the cut comment may take, after the note and the tail it keeps.
budget :: Text -> [Text] -> Int
budget note suffix = max 0 (maxChars - T.length note - T.length (T.intercalate "\n" suffix) - 1024)

-- | The lines that must stay: the footer, and whatever follows it.
breakAtTail :: [Text] -> ([Text], [Text])
breakAtTail = break ("<sub>To mark a line wrong" `T.isPrefixOf`)

-- | The lines that fit the budget, keeping the first ones.
takeWithin :: Int -> [Text] -> [Text]
takeWithin limit = go 0 []
  where
    go _ kept [] = reverse kept
    go used kept (line : rest)
      | used + T.length line + 1 > limit = reverse kept
      | otherwise = go (used + T.length line + 1) (line : kept) rest

-- | The lines without a heading, the opening of a fold or the start of a list
-- at their end, as the cut left nothing under it. The severity of findings is
-- a heading in bold, and a line that starts a list ends with a colon.
withoutBareEnd :: [Text] -> [Text]
withoutBareEnd = dropWhileEnd (\line -> T.null line || opens line)
  where
    opens line = any (`T.isPrefixOf` line) ["#", "<details"] || any (`T.isSuffixOf` line) ["**", ":"]

-- | The marks that close what the kept lines left open: a fenced code
-- block first, then every @details@ fold.
closeOpen :: [Text] -> [Text]
closeOpen kept = fence <> folds
  where
    fence = ["```" | odd (length (filter isFence kept))]
    folds = replicate (max 0 (opened - closed)) "</details>"
    opened = length (filter (T.isInfixOf "<details") kept)
    closed = length (filter (T.isInfixOf "</details>") kept)
    isFence line = "```" `T.isPrefixOf` T.stripStart line
