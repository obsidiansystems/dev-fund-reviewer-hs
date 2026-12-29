-- | A step 1, a run and their step 2, for the examples of the scorer and
-- of the Milestone 1 score.
module Dfreview.Eval.TestScore
  ( criterionWith
  , step1
  , measured
  , judgedAs
  , countsWith
  , evidenceWith
  , itemVerdict
  ) where

import Data.Text (Text)
import Dfreview.Eval.Frame (Stratum (..))
import Dfreview.Eval.Run (EvalRecord (..))
import Dfreview.Eval.Score.M1 (M1Counts, m1Milestone)
import Dfreview.Eval.Sheet
import Dfreview.Eval.Sheet.Publication (Publication (..))
import Dfreview.Eval.Sheet.Reveal (JudgedLine (..), Judgment, Step2 (..), revealSheet)
import Dfreview.Types.Artifacts (EvidenceArtifact (..), Spend (..))
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), ItemState (..))
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Verdict (..))

-- | A criterion with the grader's verdict, whether the bot could have
-- checked it, and whether deciding it needs a quality call.
criterionWith :: Text -> Maybe GraderVerdict -> Maybe Bool -> Maybe Bool -> SheetCriterion
criterionWith ident verdict checkable qualityCall =
  SheetCriterion
    { sheetCriterionId = ident
    , sheetCriterionKind = "deliverable"
    , sheetCriterionText = "a doc"
    , sheetCriterionLine = Nothing
    , sheetCriterionVerdict = verdict
    , sheetCriterionCheckable = checkable
    , sheetCriterionWhy = Nothing
    , sheetCriterionQualityCall = qualityCall
    , sheetCriterionNote = ""
    }

-- | A complete step 1 of an accepted milestone: the grader finds A1 met
-- and A2 not met, and the bot could have checked both.
step1 :: Step1
step1 =
  Step1
    { step1Sheet = "blind"
    , step1Version = 1
    , step1Issue = 7
    , step1Title = "Test milestone 1"
    , step1Url = "https://example.test/issues/7"
    , step1Cutoff = Nothing
    , step1Stratum = Just Accepted
    , step1CriteriaSource = "the approved proposal"
    , step1Delivery = []
    , step1Links = []
    , step1Criteria = [criterionWith "A1" (Just GraderMet) (Just True) (Just False), criterionWith "A2" (Just GraderNotMet) (Just True) (Just False)]
    , step1Problems = Nothing
    , step1Flags = []
    , step1Grader = ""
    , step1RecordedAt = ""
    , step1Salt = "00"
    }

-- | A run that gave A1 a Met and A2 no verdict, and found the release link
-- missing.
measured :: EvalRecord
measured =
  EvalRecord
    { recordIssue = 7
    , recordCutoff = Nothing
    , recordStarter = Nothing
    , recordTeamStaff = False
    , recordChecks = Nothing
    , recordEvidence = Just (evidenceWith [CheckedItem{checkedId = "EC-08", checkedTitle = "Release link", checkedState = Missing, checkedBlocks = True, checkedWhy = Nothing, checkedAsk = "Add a link to the release."}])
    , recordAssessment = Just Assessment{assessmentVerdicts = [itemVerdict "A1" Met], assessmentClaims = [], assessmentModel = "", assessmentStopped = Nothing}
    , recordError = Nothing
    }

-- | Step 2 of a step 1 and a run, with the grader's judgment of each line
-- named by its id; a line not named stays unjudged.
judgedAs :: Step1 -> EvalRecord -> [(Text, Judgment)] -> Either Text Step2
judgedAs sheet rec marks = do
  let published = Publication{publicationUrl = "https://github.com/example/repo/issues/1#issuecomment-1", publicationAt = read "2026-11-30 00:00:00 UTC"}
  step2 <- revealSheet sheet published rec (read "2026-12-01 00:00:00 UTC") []
  pure step2{step2Lines = [l{judgedLineJudgment = lookup (judgedLineId l) marks} | l <- step2Lines step2]}

-- | The Milestone 1 counts of a run against a step 1, with its lines
-- judged by id.
countsWith :: Step1 -> EvalRecord -> [(Text, Judgment)] -> Either Text M1Counts
countsWith sheet rec marks = do
  step2 <- judgedAs sheet rec marks
  m1Milestone sheet step2 rec

evidenceWith :: [CheckedItem] -> EvidenceArtifact
evidenceWith items =
  EvidenceArtifact
    { evidenceCompleteness =
        Completeness
          { completenessNoReport = False
          , completenessItems = items
          , completenessCriteria = []
          , completenessChecklist = "1"
          }
    , evidenceMap = Nothing
    , evidenceModel = Nothing
    , evidenceStop = False
    , evidenceAiSkipped = Nothing
    , evidenceSpend = Spend []
    }

itemVerdict :: Text -> Verdict -> ItemVerdict
itemVerdict item v =
  ItemVerdict
    { verdictItem = item
    , verdictVerdict = v
    , verdictReason = ""
    , verdictChecked = Nothing
    , verdictClaims = []
    , verdictRefutation = Nothing
    }
