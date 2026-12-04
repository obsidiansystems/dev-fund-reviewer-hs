module Dfreview.Eval.ScoreSpec (spec) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Dfreview.Eval.Frame (Stratum (..))
import Dfreview.Eval.Score
import Dfreview.Eval.Sheet
import Dfreview.Types.Artifacts (EvidenceArtifact (..), Spend (..))
import Dfreview.Types.Evidence
import Dfreview.Types.Verdict (ItemVerdict (..), Verdict (..))
import Test.Hspec

criterion :: Text -> Maybe GraderVerdict -> Maybe Bool -> Maybe Bool -> SheetCriterion
criterion ident verdict checkable qualityCall =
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

spec :: Spec
spec = describe "Dfreview.Eval.Score" $ do
  describe "acceptable, the three rules" $ do
    it "a heads-up agrees only where the criterion needs a quality call" $ do
      agrees (acceptable (criterion "A1" (Just GraderMet) (Just True) (Just True))) OutcomeHeadsUp `shouldBe` True
      agrees (acceptable (criterion "A1" (Just GraderMet) (Just True) (Just False))) OutcomeHeadsUp `shouldBe` False

    it "Can't verify agrees only where the bot could not have checked" $ do
      agrees (acceptable (criterion "A1" (Just GraderMet) (Just False) (Just False))) OutcomeCannotVerify `shouldBe` True
      agrees (acceptable (criterion "A1" (Just GraderMet) (Just True) (Just False))) OutcomeCannotVerify `shouldBe` False

    it "otherwise the grader's own verdict agrees" $ do
      agrees (acceptable (criterion "A1" (Just GraderPartly) (Just True) (Just False))) OutcomePartly `shouldBe` True
      agrees (acceptable (criterion "A1" (Just GraderPartly) (Just True) (Just False))) OutcomeMet `shouldBe` False

    it "a missing verdict never agrees" $
      agrees (acceptable (criterion "A1" (Just GraderMet) (Just True) (Just False))) OutcomeMissing `shouldBe` False

  describe "agreement, weighted by the eligible counts" $ do
    it "weights each stratum by its eligible issues on a hand example" $ do
      -- accepted: 1 of 2 criteria; sent-back: 3 of 3. With 4 accepted and
      -- 1 sent-back eligible, the overall figure is
      -- 4/5 * 1/2 + 1/5 * 1 = 0.6, not the pooled 2/3.
      let ms =
            [ MilestoneScore 1 (Just Accepted) [CriterionScore "A1" ["met"] OutcomeMet True] Nothing [] (Just False) Nothing
            , MilestoneScore 2 (Just Accepted) [CriterionScore "A1" ["met"] OutcomeMissing False] Nothing [] (Just False) Nothing
            , MilestoneScore 3 (Just SentBack) [CriterionScore "A1" ["met"] OutcomeMet True] (Just True) [] Nothing Nothing
            ]
          weights = Weights 4 1
          pooled = metricsOf ms
          accepted = metricsOf [m | m <- ms, milestoneScoreStratum m == Just Accepted]
          sentBack = metricsOf [m | m <- ms, milestoneScoreStratum m == Just SentBack]
      overallRate weights pooled accepted sentBack `shouldSatisfy` \r -> case r of
        Just v -> abs (v - 0.6) < 1e-9
        Nothing -> False
      metricsRate pooled `shouldBe` Just (2 / 3)

    it "falls back to the pooled rate without weights" $ do
      let ms = [MilestoneScore 1 (Just Accepted) [CriterionScore "A1" ["met"] OutcomeMet True] Nothing [] Nothing Nothing]
      overallRate (Weights 0 0) (metricsOf ms) (metricsOf ms) (metricsOf ms) `shouldBe` Just 1

  describe "the catch rule" $ do
    it "catches a Not met on the problem's criterion" $ do
      let problem = Problem "A1" "the doc is missing"
          verdict = itemVerdict "A1" NotMet
      caughtBy problem (Map.fromList [("A1", "A1")]) [verdict] Nothing
        `shouldBe` Just "Not met on A1"

    it "catches a Partly met" $ do
      let problem = Problem "A1" "half"
          verdict = itemVerdict "A1" Partly
      caughtBy problem (Map.fromList [("A1", "A1")]) [verdict] Nothing
        `shouldSatisfy` \r -> case r of
          Just t -> T.isPrefixOf "Partly met" t
          Nothing -> False

    it "catches a Can't verify whose reason lies in the delivery" $ do
      let problem = Problem "A1" "private repo"
          verdict = (itemVerdict "A1" CannotVerify) {verdictReason = "Can't verify. PRIVATE_REPOSITORY: the repository is private"}
      caughtBy problem (Map.fromList [("A1", "A1")]) [verdict] Nothing
        `shouldBe` Just "Can't verify on A1"

    it "catches an evidence item missing" $ do
      let problem = Problem "EC-08" "no link to the release"
          evidence = evidenceWith [CheckedItem "EC-08" "Release link" Missing True Nothing "add it"]
      caughtBy problem Map.empty [] (Just evidence)
        `shouldBe` Just "the evidence check finds EC-08 missing"

    it "catches nothing on a Met or a heads-up" $ do
      let problem = Problem "A1" "fine"
          met = itemVerdict "A1" Met
          headsUp = itemVerdict "A1" HeadsUp
      caughtBy problem (Map.fromList [("A1", "A1")]) [met] Nothing `shouldBe` Nothing
      caughtBy problem (Map.fromList [("A1", "A1")]) [headsUp] Nothing `shouldBe` Nothing

    it "catches nothing on a checklist item the evidence check found" $ do
      let problem = Problem "EC-08" "fine"
          evidence = evidenceWith [CheckedItem "EC-08" "Release link" Present False Nothing ""]
      caughtBy problem Map.empty [] (Just evidence) `shouldBe` Nothing

  describe "the Milestone 1 bar" $ do
    it "is met at exactly 85%" $ do
      atBar (Count 102 120) `shouldBe` True
      atBar (Count 101 120) `shouldBe` False
      atBar (Count 17 20) `shouldBe` True
      atBar (Count 16 20) `shouldBe` False
      atBar (Count 0 0) `shouldBe` False

    it "is 0.85" $ m1Bar `shouldBe` 0.85

  describe "summarize" $ do
    it "reports the catch share and the weighted overall" $ do
      let ms =
            [ MilestoneScore 1 (Just SentBack) [CriterionScore "A1" ["met"] OutcomeMet True] (Just True) ["Not met on A1"] Nothing Nothing
            , MilestoneScore 2 (Just SentBack) [CriterionScore "A1" ["met"] OutcomeMet True] (Just False) [] Nothing Nothing
            ]
          s = summarize (Weights 3 2) ms
      summaryCaught s `shouldBe` (1, 2)
      summaryOverall s `shouldSatisfy` \r -> case r of
        Just v -> v > 0.9
        Nothing -> False

evidenceWith :: [CheckedItem] -> EvidenceArtifact
evidenceWith items =
  EvidenceArtifact
    { evidenceCompleteness =
        Completeness
          { completenessNoReport = False
          , completenessItems = items
          , completenessCriteria = []
          , completenessChecklist = "1"
          , completenessNotes = []
          }
    , evidenceMap = Nothing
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
