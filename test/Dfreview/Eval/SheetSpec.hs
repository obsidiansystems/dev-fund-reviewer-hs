module Dfreview.Eval.SheetSpec (spec) where

import Data.Text qualified as T
import Dfreview.Eval.Frame (Stratum (..))
import Dfreview.Eval.Run (EvalRecord (..))
import Dfreview.Eval.Sheet
import Dfreview.Eval.Sheet.Reveal
import Test.Hspec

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

record :: EvalRecord
record =
  EvalRecord
    { recordIssue = 7
    , recordCutoff = Just "2026-06-30T13:03:42Z"
    , recordChecks = Nothing
    , recordEvidence = Nothing
    , recordAssessment = Nothing
    , recordError = Nothing
    }

spec :: Spec
spec = describe "Dfreview.Eval.Sheet" $ do
  describe "step1Gaps" $ do
    it "accepts a filled-in criterion" $
      step1Gaps (sheet (Just GraderMet) Nothing) `shouldBe` []

    it "asks for a verdict and for the problems of a sent-back milestone" $ do
      step1Gaps (sheet Nothing Nothing) `shouldSatisfy` \gaps -> case gaps of
        (_ : _) -> "A1: no verdict" `elem` gaps
        [] -> False
      step1Gaps ((sheet (Just GraderMet) (Just [])){step1Stratum = Just SentBack})
        `shouldSatisfy` \gaps -> "problems: none. A sent-back milestone has at least one problem a reviewer raised" `elem` gaps

  describe "revealSheet" $ do
    it "refuses a step 1 that is not complete" $ do
      let now = read "2026-12-01 00:00:00 UTC"
      case revealSheet (sheet Nothing Nothing) record now [] of
        Left why -> why `shouldSatisfy` \t -> "is not complete" `T.isInfixOf` t
        Right _ -> expectationFailure "expected the reveal to be refused"

    it "records step 1's hash" $ do
      let now = read "2026-12-01 00:00:00 UTC"
          step1 = sheet (Just GraderMet) Nothing
      case revealSheet step1 record now [] of
        Left why -> expectationFailure (show why)
        Right step2 -> step2Step1Sha256 step2 `shouldBe` step1Hash step1

  describe "orderProblem" $ do
    it "refuses a step 1 changed after the reveal" $ do
      let now = read "2026-12-01 00:00:00 UTC"
          step1 = sheet (Just GraderMet) Nothing
      case revealSheet step1 record now [] of
        Left why -> expectationFailure (show why)
        Right step2 -> do
          orderProblem step1 step2 `shouldBe` Nothing
          orderProblem (sheet (Just GraderNotMet) Nothing) step2 `shouldSatisfy` \case
            Just _ -> True
            Nothing -> False
