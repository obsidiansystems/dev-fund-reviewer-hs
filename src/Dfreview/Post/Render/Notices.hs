-- | The notices a comment carries before its sections: that a measurement
-- posts nothing and reads web pages as they are now, that the issue is
-- closed, that the AI review gave no verdict or stopped early, that the test
-- host's result was not used or that it gave none, how a review that lacks
-- one of these is repeated, and an amount of Canton Coin that the report
-- gives and the proposal nowhere holds. Each notice is its own paragraph.
module Dfreview.Post.Render.Notices (notices, amountNotice) where

import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (isJust)
import Data.Text (Text)
import Dfreview.Checks.Amounts (Amount (..), OtherAmount (..), otherAmount)
import Dfreview.Post.Escape (plain)
import Dfreview.Post.Input (ReviewData (..), assessmentOf, reportRead, unjudged)
import Dfreview.Post.Render.Sources (Source, lineOfProposal, sourcesEnd)
import Dfreview.Text (mentioned)
import Dfreview.Trigger.Status (whoCanVerify)
import Dfreview.Types.Artifacts (AssessArtifact (..), EvidenceArtifact (..), StaticAnalysisArtifact (..))
import Dfreview.Types.Evidence (Completeness (..))
import Dfreview.Types.Milestone (Context (..), IssueRef (..), IssueState (..), ReportComment (..), Spec (..), commentName)
import Dfreview.Types.Run (Mode (..), RunInfo (..))
import Dfreview.Types.Verdict (Assessment (..))
import Dfreview.Types.Writes (StartArtifact (..))
import Dfreview.Verify.Claims.Common (linesWords)

-- | The notices of a review, each followed by a blank line.
notices :: ReviewData -> [Text]
notices review = concatMap withBlank (concat [measure, closed, lacks, again, amounts])
  where
    withBlank notice = [notice, ""]
    start = reviewStart review
    context = checksContext (reviewChecks review)
    state = issueRefState (contextIssue context)
    measure = [measureLine | runMode (startRun start) == Measure] <> [pagesLine | isJust (startAsOf start)]
    closed = [closedLine | state == Closed]
    lacks = aiSkipped <> stopped <> sandbox
    -- without a report there is no review to repeat
    again = [repeatLine state (startChampions start) | not (null lacks), reportRead review]
    aiSkipped
      | isJust (assessmentOf review) = []
      | otherwise = case aiSkippedWhy review of
          Just why -> ["The AI review " <> unjudged review <> " (" <> plain 200 why <> "), so no criterion has a verdict."]
          Nothing -> []
    stopped = case assessmentOf review >>= assessmentStopped of
      Just why ->
        ["The AI review stopped early (" <> plain 200 why <> "). A criterion it did not reach is Can't verify."]
      Nothing -> []
    sandbox = case reviewSandboxNote review of
      Just why -> ["The test host's result was not used: " <> plain 200 why <> "."]
      -- the verify job refused no result; the assess job notes why when the
      -- test host gave none
      Nothing -> [why <> " " <> untestedLine | Just why <- [reviewAssess review >>= assessSandboxRefused]]
    amounts = [said <> sourcesEnd sources | Just (said, sources) <- [amountNotice context]]

-- | Why the AI review gave no verdict, when it gave none: the evidence
-- check's word first, unless it found no report, then the assess job's.
aiSkippedWhy :: ReviewData -> Maybe Text
aiSkippedWhy review = case reviewEvidence review of
  Just evidence
    | not (completenessNoReport (evidenceCompleteness evidence))
    , Just why <- evidenceAiSkipped evidence ->
        Just why
  _ -> reviewAssess review >>= assessAiSkipped

-- | How a review that lacks a part is started again, on an issue in this
-- state whose milestone has these champions. The review's state holds the
-- report's hash, so the daily pass repeats no review of an open issue while
-- the report is unchanged, and it skips closed issues.
repeatLine :: IssueState -> [Text] -> Text
repeatLine state champions = case state of
  Open -> "The bot starts a new review when the grantee posts or edits a delivery report, or on `/verify`."
  Closed -> "A " <> whoCanVerify champions <> " can start a new review with `/verify`."

-- | What the comment says when the delivery report gives an amount that the
-- proposal nowhere holds ('otherAmount'), and the lines of both that it names.
-- It says neither why they differ nor which is due.
amountNotice :: Context -> Maybe (Text, [Source])
amountNotice context = do
  proposal <- specProposal (contextSpec context)
  OtherAmount{otherComment = comment, otherLine = line, otherGiven = given, otherSet = set} <- otherAmount context
  let reportLine = (linesWords line line <> " of " <> commentName context comment, Just (reportUrl comment))
      (setLines, setAmounts) = unzip set
  pure
    ( "The delivery report gives "
        <> list given
        <> " on a line about funding or payment, and the proposal sets "
        <> list setAmounts
        <> " for this milestone."
    , reportLine : map (lineOfProposal proposal) (nubOrd setLines)
    )
  where
    list = mentioned . map (plain 40 . amountWords)

-- | What a measurement run says of itself.
measureLine :: Text
measureLine =
  "This is a measurement run: every criterion is checked, nothing is posted and the board is not changed."

-- | What a measurement with a cutoff says of web pages, which have no
-- history to read as GitHub's do.
pagesLine :: Text
pagesLine =
  "A web page is read as it is now, not as it was at the cutoff."

-- | What a review on a closed issue says of itself.
closedLine :: Text
closedLine =
  "This issue is closed, so this review is retrospective: it tags nobody and leaves the board as it is."

-- | What a review with no result of the test host says of the delivered
-- code.
untestedLine :: Text
untestedLine = "This review built and tested nothing of the delivered code."
