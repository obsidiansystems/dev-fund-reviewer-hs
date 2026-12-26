-- | What stands on top of the bot's comment, under its header, so that a
-- reader sees the result before the details: each verdict with the criteria
-- that got it, then what the evidence check and the code checks found.
module Dfreview.Post.Render.Summary (summary) where

import Data.Maybe (isNothing, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.Render.Checks (failedChecks, notChecked)
import Dfreview.Post.Render.Criteria (judgedCriteria)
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
      [ "| " <> verdictLabel verdict <> " | " <> T.intercalate ", " items <> " |"
      | verdict <- needingALook
      , let items = [item | (item, given) <- judged, given == verdict]
      , not (null items)
      ]
    judged = [(criterionId criterion, verdictVerdict v) | (criterion, Just v) <- judgedCriteria review rechecked]
    line = case maybeToList evidence <> findings of
      [] -> []
      found -> [T.intercalate " · " found, ""]
    evidence = ("Evidence check: " <>) . evidenceState review <$> reviewEvidence review
    findings =
      [plural (length failed) "finding" <> " from the code checks" | not (null failed) || isNothing (notChecked review)]
    failed = failedChecks review

-- | The verdicts, those that ask for a person's look first.
needingALook :: [Verdict]
needingALook = [NotMet, Partly, CannotVerify, HeadsUp, Met]
