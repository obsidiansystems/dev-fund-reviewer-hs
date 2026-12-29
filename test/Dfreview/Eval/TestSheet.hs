-- | A step 1 sheet for the examples of the sheet's modules: one criterion,
-- A1, and the answers the example gives.
module Dfreview.Eval.TestSheet (criterion, sheet, record, fixtureRecord) where

import Data.Text qualified as T
import Dfreview.Eval.Frame (Stratum (..))
import Dfreview.Eval.Run (EvalRecord (..), readRecord)
import Dfreview.Eval.Sheet (GraderVerdict, Problem, SheetCriterion (..), Step1 (..))

-- | Criterion A1, checkable and with no quality call, with the given verdict.
criterion :: Maybe GraderVerdict -> SheetCriterion
criterion verdict =
  SheetCriterion
    { sheetCriterionId = "A1"
    , sheetCriterionKind = "deliverable"
    , sheetCriterionText = "a doc"
    , sheetCriterionLine = Just 1
    , sheetCriterionVerdict = verdict
    , sheetCriterionCheckable = Just True
    , sheetCriterionWhy = Nothing
    , sheetCriterionQualityCall = Just False
    , sheetCriterionNote = ""
    }

-- | A blind step 1 of issue 7, accepted, with criterion A1 and the given
-- verdict and problems.
sheet :: Maybe GraderVerdict -> Maybe [Problem] -> Step1
sheet verdict problems =
  Step1
    { step1Sheet = "blind"
    , step1Version = 1
    , step1Issue = 7
    , step1Title = "Test milestone 1"
    , step1Url = "https://example.test/issues/7"
    , step1Cutoff = Just "2026-06-30T13:03:42Z"
    , step1Stratum = Just Accepted
    , step1CriteriaSource = "the approved proposal"
    , step1Delivery = []
    , step1Links = []
    , step1Criteria = [criterion verdict]
    , step1Problems = problems
    , step1Flags = []
    , step1Grader = ""
    , step1RecordedAt = ""
    , step1Salt = "00"
    }

-- | The record of a run of issue 7 that left no checks, no evidence check
-- and no verdicts.
record :: EvalRecord
record =
  EvalRecord
    { recordIssue = 7
    , recordCutoff = Just "2026-06-30T13:03:42Z"
    , recordStarter = Nothing
    , recordTeamStaff = False
    , recordChecks = Nothing
    , recordEvidence = Nothing
    , recordAssessment = Nothing
    , recordError = Nothing
    }

-- | The record of the run folder in the fixtures.
fixtureRecord :: IO EvalRecord
fixtureRecord = readRecord "test/fixtures/eval-run" >>= either (fail . T.unpack) pure
