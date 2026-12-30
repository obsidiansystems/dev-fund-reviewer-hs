-- | The @### Criteria@ section: one line per criterion of the spec, with
-- its verdict, its reason and the sources the verdict cites, or a heads-up
-- for a criterion the review checked but did not judge, or, when no
-- criteria could be read, why; then what a heads-up is, which of the
-- criteria are the whole grant's, what the proposal says of the milestone
-- outside its lists, and the criteria of the proposal that this milestone
-- is not judged by, each with its points on lines of their own. The line of
-- a judged criterion that is cut links the line of the proposal on which it
-- starts.
module Dfreview.Post.Render.Criteria (criteriaSection, criterionSources, judgedCriteria, namedCriterion, verdictWords) where

import Data.Ix (inRange)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Fingerprint (lineId)
import Dfreview.Markdown (withoutEndMarks)
import Dfreview.Post.Escape (plain, prose)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Post.Render.Sources (Source, numberedSources, sourceWords, sourcesEnd)
import Dfreview.Text (sentenceList)
import Dfreview.Types.Artifacts (StaticAnalysisArtifact (..))
import Dfreview.Types.Claim (ClaimInput (..), SpecDoc (..), VerifiedClaim (..))
import Dfreview.Types.Milestone (Criterion (..), Proposal (..), Spec (..), contextSpec, criteriaProposal)
import Dfreview.Types.Verdict (ItemVerdict (..), Verdict (..), verdictLabel)
import Dfreview.Verify.Claims.Common (linesWords, proposalUrl)

-- | The section, as lines. A criterion has no verdict when the AI review
-- did not run or did not finish; the notices or the evidence section above
-- say why.
criteriaSection :: Int -> ReviewData -> Rechecked -> [Text]
criteriaSection issue review rechecked =
  ["### Criteria", ""]
    <> judged
    <> headsUp
    <> ofGrant
    <> outside
    <> notJudged
  where
    spec = contextSpec (checksContext (reviewChecks review))
    judged = case judgedCriteria review rechecked of
      [] -> [T.unwords ("No criterion is judged." : map (sentence . plain 300) (specNotes spec))]
      criteria -> map (uncurry (criterionTextLine issue spec rechecked)) criteria
    headsUp
      | any ((== HeadsUp) . verdictVerdict) (recheckedVerdicts rechecked) =
          ["", "A heads-up gives no verdict: the criterion needs a person's quality call."]
      | otherwise = []
    ofGrant = case maybe [] proposalGrant (specProposal spec) of
      [] -> []
      idents -> ["", "The proposal sets these criteria for the whole grant, so they apply here, at its last milestone: " <> sentenceList idents <> "."]
    outside = case proposalOutside =<< specProposal spec of
      Nothing -> []
      Just text -> ["", "The proposal says this outside its lists of criteria, so it is not judged here: " <> plain 600 text]
    notJudged
      | null others = []
      | otherwise =
          ["", "The proposal sets these criteria for another milestone" <> orGrant <> ", so they are not judged here:", ""]
            <> concatMap notJudgedLines others
    others = specNotJudged spec
    -- the whole grant's criteria are among these where 'ofGrant' names none
    orGrant = if null ofGrant then " or for the whole grant" else ""

-- | The milestone's criteria in the order of its spec, each with the
-- verdict the review gave it, if it reached it.
judgedCriteria :: ReviewData -> Rechecked -> [(Criterion, Maybe ItemVerdict)]
judgedCriteria review rechecked =
  [ (criterion, Map.lookup (criterionId criterion) byItem)
  | criterion <- specCriteria (contextSpec (checksContext (reviewChecks review)))
  ]
  where
    byItem = Map.fromList [(verdictItem v, v) | v <- recheckedVerdicts rechecked]

-- | One criterion's line: its id, its label, its text, its verdict, its
-- reason and the sources its claims name. Where its text is cut, the line
-- ends with a link to its start in the proposal, unless a claim of its
-- verdict cites that line already.
criterionTextLine :: Int -> Spec -> Rechecked -> Criterion -> Maybe ItemVerdict -> Text
criterionTextLine issue spec rechecked criterion verdict = case verdict of
  Nothing -> head' <> ": **No verdict**." <> whole []
  Just v -> head' <> ": **" <> verdictLabel (verdictVerdict v) <> "**. " <> verdictWords rechecked v <> whole (verdictClaims v)
  where
    head' =
      "- `"
        <> lineId issue (kindOf verdict) (criterionId criterion)
        <> "` "
        <> shown
    shown = namedCriterion criterionLength criterion
    whole ids =
      T.concat
        [ " The whole criterion starts at " <> sourceWords [source] <> "."
        | source <- criterionSources spec criterion
        , shown /= namedCriterion maxBound criterion
        , not (any citesStart ids)
        ]
    citesStart ident = case claimInput <$> Map.lookup ident (recheckedClaims rechecked) of
      Just (SpecText ProposalText from to) -> inRange (from, to) (criterionLine criterion)
      _ -> False
    kindOf (Just v) = if verdictVerdict v == HeadsUp then "heads-up" else "verdict"
    kindOf Nothing = "verdict"

-- | Where a reader finds the whole text of a criterion: the line of the
-- proposal on which it starts. One read from the issue has no such page.
criterionSources :: Spec -> Criterion -> [Source]
criterionSources spec criterion =
  [ (linesWords line line <> " of the proposal", Just (proposalUrl proposal (Just (line, line))))
  | Just proposal <- [criteriaProposal spec]
  ]
  where
    line = criterionLine criterion

-- | A criterion that is not judged here, as an item of a list with each of
-- its further lines nested under it, every one cut by itself.
notJudgedLines :: Text -> [Text]
notJudgedLines other = zipWith (<>) ("- " : repeat "  - ") (map (plain criterionLength) (T.lines other))

-- | A criterion by its id and at most @n@ characters of its text, as its line
-- and the table on top of the comment ("Dfreview.Post.Render.Summary") name it.
namedCriterion :: Int -> Criterion -> Text
namedCriterion n criterion = "**" <> criterionId criterion <> "** " <> plain n (withoutEndMarks (criterionText criterion))

-- | The most characters of a criterion that its line shows, whether it is
-- judged here or not. A condition often stands at the end, so a long one is
-- cut late.
criterionLength :: Int
criterionLength = 300

-- | A verdict's words after its label, as its line shows them: what a
-- heads-up checked, the reason, and the sources its claims name, when
-- there are any. The grader's sheet shows a verdict in these words
-- ("Dfreview.Eval.Sheet.Reveal").
verdictWords :: Rechecked -> ItemVerdict -> Text
verdictWords rechecked v = checked <> sentence (prose 200 (verdictReason v)) <> sourcesEnd (numberedSources rechecked (verdictClaims v))
  where
    checked
      | verdictVerdict v == HeadsUp = "Checked: " <> sentence (prose 200 (fromMaybe "" (verdictChecked v))) <> " Found: "
      | otherwise = ""
