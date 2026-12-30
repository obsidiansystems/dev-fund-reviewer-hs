-- | What stands on top of the bot's comment, under its header, so that a
-- reader sees the result before the details: each verdict with the criteria
-- that got it, and the first words of each that is not Met, then what the
-- evidence check and the code checks found.
module Dfreview.Post.Render.Summary (summary) where

import Data.Maybe (isNothing, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Post.Input (ReviewData (..), reviewSpec)
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.Render.Checks (failedChecks, guessedChecks, notChecked)
import Dfreview.Post.Render.Criteria (judgedCriteria, namedCriterion)
import Dfreview.Post.Render.Evidence (evidenceState)
import Dfreview.Text (plural)
import Dfreview.Types.Milestone (Criterion (..))
import Dfreview.Types.Verdict (ItemVerdict (..), Verdict (..), verdictLabel)

-- | The summary, as lines. A review whose criteria got no verdict has no
-- table. It gives no overall verdict, which is the reviewers' to give.
summary :: ReviewData -> Rechecked -> [Text]
summary review rechecked = table <> line
  where
    table
      | null rows = []
      | otherwise = ["| Verdict | Criteria |", "|---|---|"] <> rows <> [""]
    rows =
      [ "| " <> verdictLabel verdict <> " | " <> cell verdict criteria <> " |"
      | verdict <- needingALook
      , let criteria = [criterion | (criterion, given) <- judged, given == verdict]
      , not (null criteria)
      ]
    judged = [(criterion, verdictVerdict v) | (criterion, Just v) <- judgedCriteria review rechecked]
    -- a Met leaves nothing open, so its id is enough
    cell Met = T.intercalate ", " . map criterionId
    cell _ = T.intercalate "<br>" . map (namedCriterion spec 60)
    spec = reviewSpec review
    line = case maybeToList evidence <> findings of
      [] -> []
      found -> [T.intercalate " · " found, ""]
    evidence = ("Evidence check: " <>) . evidenceState review <$> reviewEvidence review
    findings =
      [plural (length failed) "finding" <> " from the code checks" | not (null failed) || isNothing (notChecked review)]
        <> [plural (length guessed) "check" <> " did not pass at a commit the bot guessed" | not (null guessed)]
    failed = failedChecks review
    guessed = guessedChecks review

-- | The verdicts, those that ask for a person's look first.
needingALook :: [Verdict]
needingALook = [NotMet, Partly, CannotVerify, HeadsUp, Met]
