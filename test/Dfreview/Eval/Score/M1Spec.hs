module Dfreview.Eval.Score.M1Spec (spec) where

import Data.Text qualified as T
import Dfreview.Eval.Run (EvalRecord (..))
import Dfreview.Eval.Score.M1
import Dfreview.Eval.Sheet
import Dfreview.Eval.Sheet.Reveal (BotLine (..), JudgedLine (..), Judgment (..), LineKind (..), Step2 (..), orderProblem)
import Dfreview.Eval.TestScore (countsWith, criterionWith, judgedAs, measured, step1)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Eval.Score.M1" $ do
  describe "the Milestone 1 bar" $ do
    it "is met at exactly 85%" $ do
      atBar (Count 102 120) `shouldBe` True
      atBar (Count 101 120) `shouldBe` False
      atBar (Count 17 20) `shouldBe` True
      atBar (Count 16 20) `shouldBe` False
      atBar (Count 0 0) `shouldBe` False

    it "is 0.85" $ m1Bar `shouldBe` 0.85

  describe "m1Milestone" $ do
    it "refuses a step 2 of another step 1, of other lines than the bot's, or changed since its reveal" $
      case judgedAs step1 measured [("verdict:A1", JudgmentWrong), ("evidence:EC-08", JudgmentCorrect)] of
        Left why -> expectationFailure (T.unpack why)
        Right step2 -> do
          let changed = step1{step1Criteria = [criterionWith "A1" (Just GraderNotMet) (Just True) (Just False), criterionWith "A2" (Just GraderNotMet) (Just True) (Just False)]}
          either Just (const Nothing) (m1Milestone changed step2 measured) `shouldBe` orderProblem changed step2
          m1Milestone step1 step2 measured{recordAssessment = Nothing} `shouldBe` Left "step 2 of 7 is not the bot's revealed lines"
          m1Milestone step1 step2{step2Lines = drop 1 (step2Lines step2)} measured
            `shouldBe` Left "step 2 of 7 does not hold the lines its reveal showed: a line was taken out, added or changed since"
          m1Milestone step1 step2{step2RevealedAt = "2026-11-01T00:00:00Z"} measured
            `shouldBe` Left "step 2 of 7 is not as its reveal wrote it: what the reveal recorded changed since"

    it "counts as correct a verdict line that agrees with step 1 and an evidence line judged not useful, and a criterion without a verdict as a wrong verdict line" $ do
      let expected = M1Counts{m1CountAll = Count{countCorrect = 2, countTotal = 3}, m1CountVerdicts = Count{countCorrect = 1, countTotal = 2}, m1CountEvidence = Count{countCorrect = 1, countTotal = 1}, m1CountUnjudged = 0}
      countsWith step1 measured [("verdict:A1", JudgmentCorrect), ("evidence:EC-08", JudgmentNotUseful)] `shouldBe` Right expected

    it "counts a verdict line judged correct as wrong where step 1 does not accept the verdict" $ do
      let notMet = step1{step1Criteria = [criterionWith "A1" (Just GraderNotMet) (Just True) (Just False), criterionWith "A2" (Just GraderNotMet) (Just True) (Just False)]}
      m1CountVerdicts <$> countsWith notMet measured [("verdict:A1", JudgmentCorrect)] `shouldBe` Right Count{countCorrect = 0, countTotal = 2}

    it "counts a line nobody judged in the total, and not as correct" $ do
      let counts = countsWith step1 measured [("verdict:A1", JudgmentCorrect)]
      m1CountEvidence <$> counts `shouldBe` Right Count{countCorrect = 0, countTotal = 1}
      m1CountUnjudged <$> counts `shouldBe` Right 1

    it "counts a line judged wrong as wrong, a verdict line that agrees with step 1 included" $
      m1CountAll <$> countsWith step1 measured [("verdict:A1", JudgmentWrong), ("evidence:EC-08", JudgmentWrong)] `shouldBe` Right Count{countCorrect = 0, countTotal = 3}

  describe "m1Totals" $ do
    it "totals no milestone at all as no line, which meets no bar" $ do
      let totals = m1Totals []
      m1TotalsAll totals `shouldBe` Count{countCorrect = 0, countTotal = 0}
      (m1TotalsMeetsBar totals, m1TotalsVerdictsMeetBar totals, m1TotalsEvidenceMeetsBar totals) `shouldBe` (False, False, False)

    it "totals each reading over the milestones, and says when they disagree on the bar" $ do
      let counts = M1Counts{m1CountAll = Count{countCorrect = 9, countTotal = 10}, m1CountVerdicts = Count{countCorrect = 3, countTotal = 4}, m1CountEvidence = Count{countCorrect = 6, countTotal = 6}, m1CountUnjudged = 1}
          totals = m1Totals [counts, counts]
      m1TotalsAll totals `shouldBe` Count{countCorrect = 18, countTotal = 20}
      (m1TotalsMeetsBar totals, m1TotalsVerdictsMeetBar totals, m1TotalsEvidenceMeetsBar totals) `shouldBe` (True, False, True)
      m1TotalsBarsDiverge totals `shouldBe` True
      m1TotalsUnjudged totals `shouldBe` 2
      m1TotalsBarsDiverge (m1Totals [counts{m1CountAll = Count{countCorrect = 10, countTotal = 10}, m1CountVerdicts = Count{countCorrect = 4, countTotal = 4}}]) `shouldBe` False

    it "says the readings agree when all miss the bar" $ do
      let missed = Count{countCorrect = 1, countTotal = 10}
      m1TotalsBarsDiverge (m1Totals [M1Counts{m1CountAll = missed, m1CountVerdicts = missed, m1CountEvidence = missed, m1CountUnjudged = 0}]) `shouldBe` False

    it "counts a verdict line judged correct as wrong where its item is no criterion of step 1" $ do
      let elsewhere = step1{step1Criteria = [criterionWith "A2" (Just GraderNotMet) (Just True) (Just False)]}
      m1CountVerdicts <$> countsWith elsewhere measured [("verdict:A1", JudgmentCorrect)] `shouldBe` Right Count{countCorrect = 0, countTotal = 2}

    it "counts every criterion as a wrong verdict line when the run left no verdicts" $
      m1CountVerdicts <$> countsWith step1 measured{recordAssessment = Nothing} [] `shouldBe` Right Count{countCorrect = 0, countTotal = 2}

    it "counts no other line when the run left no evidence check and no checks" $ do
      let counts = countsWith step1 measured{recordEvidence = Nothing} [("verdict:A1", JudgmentCorrect)]
      m1CountEvidence <$> counts `shouldBe` Right Count{countCorrect = 0, countTotal = 0}
      m1CountVerdicts <$> counts `shouldBe` Right Count{countCorrect = 1, countTotal = 2}

  describe "m1Lines" $
    it "says of every line, of the verdict lines alone and of the other lines alone how many are correct and whether that meets the bar" $ do
      let counts = M1Counts{m1CountAll = Count{countCorrect = 43, countTotal = 48}, m1CountVerdicts = Count{countCorrect = 2, countTotal = 7}, m1CountEvidence = Count{countCorrect = 41, countTotal = 41}, m1CountUnjudged = 0}
      m1Lines (m1Totals [counts])
        `shouldBe` [ "Milestone 1: 43 of 48 correct, meets the 85.0% bar"
                   , "  verdict lines alone: 2 of 7 correct, does not meet the 85.0% bar"
                   , "  other lines alone: 41 of 41 correct, meets the 85.0% bar"
                   ]
      m1Lines (m1Totals []) `shouldBe` map (<> ": 0 of 0 correct, does not meet the 85.0% bar") ["Milestone 1", "  verdict lines alone", "  other lines alone"]

  describe "percent" $
    it "gives a share to a tenth of a percent" $
      map percent [0, 0.85, 43 / 48, 1] `shouldBe` ["0.0%", "85.0%", "89.6%", "100.0%"]

  describe "asBotLine" $
    it "gives the bot's line of a judged line, without the judgment and the note" $
      asBotLine JudgedLine{judgedLineId = "gate:G1", judgedLineKind = GateLine, judgedLineItem = Just "G1", judgedLineText = "Gate one", judgedLineJudgment = Just JudgmentWrong, judgedLineNote = "no"}
        `shouldBe` BotLine{botLineId = "gate:G1", botLineKind = GateLine, botLineItem = Just "G1", botLineText = "Gate one"}
