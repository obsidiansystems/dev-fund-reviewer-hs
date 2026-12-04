-- | The notices a comment carries before its sections: that a measurement
-- posts nothing, that the issue is closed, that the AI review did not run or
-- stopped early, that the test host's result was not used, and that the
-- review stopped at the evidence check. Each notice is its own paragraph.
module Dfreview.Post.Render.Notices (notices) where

import Data.Maybe (isJust)
import Data.Text (Text)
import Dfreview.Post.Escape (plain)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Types.Artifacts (AssessArtifact (..), ChecksArtifact (..), EvidenceArtifact (..), StartArtifact (..))
import Dfreview.Types.Evidence (Completeness (..))
import Dfreview.Types.Milestone (Context (..), IssueRef (..), IssueState (..))
import Dfreview.Types.Run (Mode (..), RunInfo (..))
import Dfreview.Types.Verdict (Assessment (..))

-- | The notices of a review, each followed by a blank line.
notices :: ReviewData -> [Text]
notices review = concatMap withBlank (concat [measure, closed, aiSkipped, stopped, sandbox])
  where
    withBlank notice = [notice, ""]
    measure = [measureLine | runMode (startRun (reviewStart review)) == Measure]
    closed = [closedLine | issueRefState (contextIssue (checksContext (reviewChecks review))) == Closed]
    aiSkipped
      | isJust (reviewAssess review >>= assessAssessment) = []
      | otherwise = case aiSkippedWhy review of
          Just why -> ["The AI review did not run (" <> plain 200 why <> "), so no criterion has a verdict."]
          Nothing -> []
    stopped = case reviewAssess review >>= assessAssessment >>= assessmentStopped of
      Just why ->
        ["The AI review stopped early (" <> plain 200 why <> "). A criterion it did not reach is Can't verify."]
      Nothing -> []
    sandbox = maybe [] (\note -> [note]) (reviewSandboxNote review)

-- | Why the AI review did not run, when it did not: the evidence check's
-- word first, then the investigate pass's, then that no assessment came.
aiSkippedWhy :: ReviewData -> Maybe Text
aiSkippedWhy review = case reviewEvidence review of
  Just evidence
    | not (completenessNoReport (evidenceCompleteness evidence)) ->
        evidenceAiSkipped evidence
  _ -> case reviewAssess review of
    Just assess -> assessAiSkipped assess
    Nothing -> Nothing

-- | What a measurement run says of itself.
measureLine :: Text
measureLine =
  "This is a measurement run: every criterion is checked, nothing is posted and the board is not changed."

-- | What a review on a closed issue says of itself.
closedLine :: Text
closedLine =
  "This issue is closed, so this review is retrospective: it tags nobody and leaves the board as it is."
