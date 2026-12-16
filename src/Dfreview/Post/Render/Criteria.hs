-- | The @### Criteria@ section: one line per criterion of the spec, with
-- its verdict, its reason and the sources the verdict cites; then a
-- heads-up line for a criterion the review checked but did not judge, and
-- the criteria of the proposal that this milestone is not judged by.
module Dfreview.Post.Render.Criteria (criteriaSection) where

import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Dfreview.Fingerprint (lineId)
import Dfreview.Post.Escape (plain, prose)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Post.Render.Sources (numberedSources, sourceWords)
import Dfreview.Types.Artifacts (StaticAnalysisArtifact (..))
import Dfreview.Types.Milestone (Criterion (..), Spec (..), contextSpec)
import Dfreview.Types.Verdict (ItemVerdict (..), Verdict (..), verdictLabel)

-- | The section, as lines. A criterion with no verdict says the review
-- did not reach it.
criteriaSection :: Int -> ReviewData -> Rechecked -> [Text]
criteriaSection issue review rechecked = ["### Criteria", ""] <> map line criteria <> notJudged
  where
    criteria = specCriteria (contextSpec (checksContext (reviewChecks review)))
    byItem = Map.fromList [(verdictItem v, v) | v <- recheckedVerdicts rechecked]
    line criterion = criterionTextLine issue rechecked criterion (Map.lookup (criterionId criterion) byItem)
    notJudged
      | null others = []
      | otherwise =
          ["", "The proposal sets these criteria for another milestone or for the whole grant, so they are not judged here:", ""]
            <> ["- " <> plain 300 other | other <- others]
    others = specNotJudged (contextSpec (checksContext (reviewChecks review)))

-- | One criterion's line: its id, its label, its text, its verdict, its
-- reason and the sources its claims name.
criterionTextLine :: Int -> Rechecked -> Criterion -> Maybe ItemVerdict -> Text
criterionTextLine issue rechecked criterion verdict = case verdict of
  Nothing -> head' <> ": **No verdict**. The review did not reach this criterion."
  Just v
    | verdictVerdict v == HeadsUp ->
        head' <> ": **Heads-up**. Checked: " <> headsUp v <> " Found: " <> sentence (prose 200 (verdictReason v)) <> " Sources: " <> sources v <> "."
    | otherwise ->
        head'
          <> ": **"
          <> verdictLabel (verdictVerdict v)
          <> "**. "
          <> sentence (prose 200 (verdictReason v))
          <> " Sources: "
          <> sources v
          <> "."
  where
    head' =
      "- `"
        <> lineId issue (kindOf verdict) (criterionId criterion)
        <> "` **"
        <> criterionId criterion
        <> "** "
        <> plain 120 (criterionText criterion)
    kindOf (Just v) = if verdictVerdict v == HeadsUp then "heads-up" else "verdict"
    kindOf Nothing = "verdict"
    sources v = case numberedSources rechecked (verdictClaims v) of
      [] -> ""
      found -> sourceWords rechecked found
    headsUp v = sentence (prose 200 (fromMaybe "" (verdictChecked v)))
