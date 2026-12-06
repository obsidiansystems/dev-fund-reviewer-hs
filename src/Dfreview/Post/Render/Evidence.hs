-- | The @### Evidence check@ section: whether the delivery report holds
-- what a reviewer needs, what is missing and what the grantee is asked to
-- add, why the review stopped or went on, and how to start it again by
-- editing the report, within the daily run limit.
module Dfreview.Post.Render.Evidence (evidenceSection) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Dfreview.Fingerprint (lineId)
import Dfreview.Post.Escape (plain)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Text (plural)
import Dfreview.Types.Artifacts (EvidenceArtifact (..))
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), missingItems)

-- | The section, as lines. A review with no evidence check has no section.
evidenceSection :: Int -> ReviewData -> [Text]
evidenceSection issue review = case reviewEvidence review of
  Nothing -> []
  Just evidence -> heading <> [""] <> body
    where
      completeness = evidenceCompleteness evidence
      heading = ["### Evidence check: " <> stateWord (completenessNoReport completeness) (missingItems completeness)]
      body
        | completenessNoReport completeness = [noReportLine, ""]
        | otherwise =
            missingLines issue completeness
              <> [""]
              <> stopLines (reviewDailyRuns review) (evidenceStop evidence) (missingItems completeness)
              <> [""]

-- | The heading's word: what the evidence check found.
stateWord :: Bool -> [CheckedItem] -> Text
stateWord noReport missing
  | noReport = "no delivery report"
  | null missing = "complete"
  | otherwise = "incomplete"

-- | The line of a review that found no report.
noReportLine :: Text
noReportLine = "No delivery report was found on this issue, so there is no evidence to check yet."

-- | One line per missing item, with what the grantee is asked to add.
missingLines :: Int -> Completeness -> [Text]
missingLines issue completeness = map (missingLine issue) (missingItems completeness)

-- | A missing item's line: its id, its title, why it is missing, and the ask.
missingLine :: Int -> CheckedItem -> Text
missingLine issue item =
  "- `"
    <> lineId issue "evidence" (checkedId item)
    <> "` **"
    <> plain 160 (checkedTitle item)
    <> ".** "
    <> sentence (plain 400 (fromMaybe "" (checkedWhy item)))
    <> " "
    <> sentence (plain 300 (checkedAsk item))

-- | Why the review stopped or went on, and, when the evidence check
-- stopped it, how to start it again by editing the report.
stopLines :: Int -> Bool -> [CheckedItem] -> [Text]
stopLines dailyRuns stopped missing
  | null missing = []
  | not stopped = ["The review continued even though evidence is missing, because a listed reviewer started it or because it is a measurement run."]
  | otherwise =
      [ "The review stopped before checking the acceptance criteria."
      , "Edit the delivery report and the check runs again. The grantee has "
          <> plural dailyRuns "run"
          <> " a day, edits included. A listed reviewer can continue the review without these with `/verify`."
      ]
