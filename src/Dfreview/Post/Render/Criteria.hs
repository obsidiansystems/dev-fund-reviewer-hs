-- | The @### Criteria@ section: one line per criterion of the spec, with
-- its verdict, its reason and the sources the verdict cites, or a heads-up
-- for a criterion the review checked but did not judge, or, when no
-- criteria could be read, why; then what a heads-up is, which of the
-- criteria are the whole grant's, what the proposal says of the milestone
-- outside its lists, and the criteria of the proposal that this milestone
-- is not judged by, each with its points on lines of their own. The line of
-- a judged criterion that is cut links the line of the proposal on which it
-- starts, and one that leads into a list of others says that it is the
-- condition over them.
module Dfreview.Post.Render.Criteria (criteriaSection, criterionSources, judgedCriteria, namedCriterion, verdictWords) where

import Data.Ix (inRange)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Fingerprint (lineId)
import Dfreview.Markdown (itemsUnder, visible, withoutEndMarks)
import Dfreview.Post.Escape (plain, prose)
import Dfreview.Post.Input (ReviewData (..), reviewSpec)
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Post.Render.Sources (Source, lineOfProposal, numberedSources, sourceWords, sourcesEnd)
import Dfreview.Text (firstToLast, sentenceList)
import Dfreview.Types.Claim (ClaimInput (..), SpecDoc (..), VerifiedClaim (..))
import Dfreview.Types.Milestone (Criterion (..), Proposal (..), Spec (..), criteriaProposal)
import Dfreview.Types.Verdict (ItemVerdict (..), Verdict (..), verdictLabel)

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
    spec = reviewSpec review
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
  | criterion <- specCriteria (reviewSpec review)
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
    shown = namedCriterion spec criterionLength criterion
    whole ids =
      T.concat
        [ " The whole criterion starts at " <> sourceWords [source] <> "."
        | source <- criterionSources spec criterion
        , shown /= namedCriterion spec maxBound criterion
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
criterionSources spec criterion = [lineOfProposal proposal (criterionLine criterion) | Just proposal <- [criteriaProposal spec]]

-- | A criterion that is not judged here, as an item of a list with each of
-- its further lines nested under it, every one cut by itself.
notJudgedLines :: Text -> [Text]
notJudgedLines other = zipWith (<>) ("- " : repeat "  - ") (map (plain criterionLength) (T.lines other))

-- | A criterion by its id and at most @n@ characters of its text, as its line
-- and the table on top of the comment ("Dfreview.Post.Render.Summary") name
-- it. One that is a condition over others is shown with their ids.
namedCriterion :: Spec -> Int -> Criterion -> Text
namedCriterion spec n criterion =
  "**" <> criterionId criterion <> "** " <> plain n (withoutEndMarks (criterionText criterion)) <> conditionWords spec criterion

-- | What follows a criterion that ends in a colon and has a list of others
-- right under it in the proposal: that it is the condition over them.
conditionWords :: Spec -> Criterion -> Text
conditionWords spec criterion
  | null others = ""
  | otherwise = " (the condition over " <> named <> ")"
  where
    -- the criteria that name the milestone are numbered before those for every
    -- milestone and for the whole grant, so one of another list, or the
    -- condition itself, can stand between those of one list
    named
      | length others > 2 && others `isInfixOf` map criterionId criteria = firstToLast others
      | otherwise = sentenceList others
    others =
      [ criterionId other
      | ":" `T.isSuffixOf` criterionText criterion
      , Just proposal <- [criteriaProposal spec]
      , let items = itemsUnder (criterionLine criterion) (visible (proposalText proposal))
      , other <- criteria
      , criterionLine other `elem` items
      ]
    criteria = specCriteria spec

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
