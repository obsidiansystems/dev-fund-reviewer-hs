module Dfreview.Eval.GateSpec (spec) where

import Dfreview.Config.Limits (Tolerance (..))
import Dfreview.Eval.Gate
import Dfreview.Eval.Score
import Test.Hspec

tolerance :: Tolerance
tolerance = Tolerance{toleranceAgreementPoints = 5.0, toleranceFewerCaught = 2}

summary :: Double -> Int -> Int -> Summary
summary overall caughtK caughtN =
  Summary
    { summaryIssues = [1, 2, 3]
    , summaryWeights = Weights 10 10
    , summaryPooled = Metrics 2 2 2 (Just overall) 2 caughtK 0 0
    , summaryAccepted = Metrics 0 0 0 Nothing 0 0 0 0
    , summarySentBack = Metrics 2 2 2 (Just overall) 2 caughtK 0 0
    , summaryOverall = Just overall
    , summaryCaught = (caughtK, caughtN)
    , summaryFlagged = (0, 0)
    , summaryM1 = Nothing
    , summaryComposition = Nothing
    }

baseline :: Double -> Int -> Maybe Baseline
baseline overall caughtK =
  Just
    Baseline
      { baselineSetAt = "2026-12-01"
      , baselineIssues = [1, 2, 3]
      , baselineWeights = Weights 10 10
      , baselineOverall = Just overall
      , baselineCaughtK = caughtK
      , baselineCaughtN = 2
      , baselineReferenceSha256 = ""
      }

spec :: Spec
spec = describe "Dfreview.Eval.Gate" $ do
  describe "toleranceGate" $ do
    it "passes a drop of 5.0 points" $
      toleranceGate tolerance (baseline 0.9 2) (summary 0.85 2 2) `shouldSatisfy` isPass

    it "fails a drop of 5.1 points" $
      toleranceGate tolerance (baseline 0.9 2) (summary 0.849 2 2) `shouldSatisfy` isFail

    it "passes one fewer caught" $
      toleranceGate tolerance (baseline 0.9 2) (summary 0.9 1 2) `shouldSatisfy` isPass

    it "fails two fewer caught" $
      toleranceGate tolerance (baseline 0.9 2) (summary 0.9 0 2) `shouldSatisfy` isFail

    it "refuses a summary of other milestones than the baseline" $
      toleranceGate tolerance (baseline 0.9 2) (summary 0.9 2 2){summaryIssues = [1, 2]}
        `shouldSatisfy` isRefuse

    it "refuses to compare with no baseline" $
      toleranceGate tolerance Nothing (summary 0.9 2 2) `shouldSatisfy` isRefuse

    it "refuses weights other than the baseline's" $
      toleranceGate tolerance (baseline 0.9 2) (summary 0.9 2 2){summaryWeights = Weights 5 15}
        `shouldSatisfy` isRefuse

  describe "needsScore" $ do
    it "asks a score for a change in an instruction folder" $ do
      needsScore ["prompts/review.md"] `shouldBe` True
      needsScore ["knowledge/canton/notes.md"] `shouldBe` True
      needsScore ["criteria/dev-fund.json"] `shouldBe` True

    it "asks a score for a change in the agent's code" $
      needsScore ["src/Dfreview/Agent/Loop.hs"] `shouldBe` True

    it "asks no score for a file no pass of the model is given" $ do
      needsScore ["config/test-host.json"] `shouldBe` False
      needsScore ["config/board.json"] `shouldBe` False
      needsScore ["config/gates.yml"] `shouldBe` False

    it "asks no score for code the model never reads" $ do
      needsScore ["src/Dfreview/Json.hs"] `shouldBe` False
      needsScore ["eval/heldout.json"] `shouldBe` False
  where
    isPass = \case
      GatePass -> True
      _ -> False
    isFail = \case
      GateFail _ -> True
      _ -> False
    isRefuse = \case
      GateRefuse _ -> True
      _ -> False
