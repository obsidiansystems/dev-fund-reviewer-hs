-- | What the @dfreview eval@ commands print: the pool, a draw, and the
-- figures of a score.
module Dfreview.Eval.CommandsSpec (spec) where

import Data.Text (Text)
import Dfreview.Eval.Commands (drawLines, hitText, poolLines, reportLines)
import Dfreview.Eval.Composition (Composition (..))
import Dfreview.Eval.Draw (HeldOut (..))
import Dfreview.Eval.Draw.Plan (PerStratum (..), defaultPlan)
import Dfreview.Eval.Draw.Pool (Pool (..), RefusalReason (..), Refused (..), Sizes (..))
import Dfreview.Eval.Frame (FrameIssue (..), FrameLabel (..), Kind (..))
import Dfreview.Eval.Guard (Hit (..))
import Dfreview.Eval.Score (Metrics (..), Summary (..), Weights (..))
import Dfreview.Eval.Score.M1 (Count (..), M1Totals (..))
import Test.Hspec

-- | An accepted project issue; 'poolLines' reads only its number.
issue :: Int -> FrameIssue
issue n =
  FrameIssue
    { frameIssueNumber = n
    , frameIssueTitle = Nothing
    , frameIssueKind = Project
    , frameIssueClosed = Nothing
    , frameIssueMilestone = Nothing
    , frameIssueLabel = Just LabelAccepted
    , frameIssueConfidence = Nothing
    , frameIssueNeverAccepted = Nothing
    , frameIssueDelivery = Nothing
    , frameIssueExcluded = Nothing
    }

-- | Metrics of this many agreeing criteria out of this many, with the rate
-- they give.
agreeing :: Int -> Int -> Metrics
agreeing agree criteria =
  Metrics
    { metricsMilestones = 1
    , metricsCriteria = criteria
    , metricsAgree = agree
    , metricsRate = if criteria == 0 then Nothing else Just (fromIntegral agree / fromIntegral criteria)
    , metricsSentBack = 0
    , metricsCaught = 0
    , metricsAccepted = 0
    , metricsFlagged = 0
    }

-- | A summary of the held-out evaluation: 2 of 3 accepted criteria, 1 of 1
-- sent-back, 1 of 2 sent-back milestones caught, and no Milestone 1 row.
summary :: Summary
summary =
  Summary
    { summaryIssues = [3, 5]
    , summaryWeights = Weights{weightsAccepted = 1, weightsSentBack = 1}
    , summaryPooled = agreeing 3 4
    , summaryAccepted = agreeing 2 3
    , summarySentBack = agreeing 1 1
    , summaryOverall = Just 0.8333
    , summaryCaught = (1, 2)
    , summaryFlagged = (0, 0)
    , summaryM1 = Nothing
    , summaryComposition = Nothing
    }

-- | Milestone 1 totals of this many correct lines out of this many.
m1Of :: Int -> Int -> Bool -> M1Totals
m1Of correct total meets =
  M1Totals
    { m1TotalsAll = Count{countCorrect = correct, countTotal = total}
    , m1TotalsVerdicts = Count 0 0
    , m1TotalsEvidence = Count 0 0
    , m1TotalsMeetsBar = meets
    , m1TotalsVerdictsMeetBar = meets
    , m1TotalsEvidenceMeetsBar = meets
    , m1TotalsUnjudged = 0
    , m1TotalsBarsDiverge = False
    }

-- | A composition of two own milestones and three of other grants, one of
-- them with LocalNet steps, with these problems.
madeOf :: [Text] -> Composition
madeOf problems =
  Composition
    { compositionOwn = [1, 2]
    , compositionOther = [3, 4, 5]
    , compositionLocalnet = [4]
    , compositionNotCounted = []
    , compositionUnrevealed = []
    , compositionProblems = problems
    }

spec :: Spec
spec = describe "Dfreview.Eval.Commands" $ do
  describe "poolLines" $ do
    it "lists each stratum's issues, the draw's sizes, and each refused issue with its reason and details" $ do
      let full = Pool{poolAccepted = map issue [1 .. 10], poolSentBack = map issue [11 .. 20], poolRefused = refused}
          refused = [Refused 21 RefExcluded (Just ["team", "own grant"]), Refused 22 RefNoDelivery Nothing]
      poolLines full
        `shouldBe` [ "accepted: 1, 2, 3, 4, 5, 6, 7, 8, 9, 10"
                   , "sent-back: 11, 12, 13, 14, 15, 16, 17, 18, 19, 20"
                   , "sizes: 10 accepted, 10 sent back"
                   , "#21: excluded, team, own grant"
                   , "#22: no-delivery"
                   ]

    it "says why the draw stops when the pool cannot fill the plan" $
      poolLines Pool{poolAccepted = [issue 3], poolSentBack = [], poolRefused = []}
        `shouldBe` [ "accepted: 3"
                   , "sent-back: "
                   , "sizes: the draw stops: the pool has 0 eligible sent-back issues; the draw needs at least 1, or the eval has no catch share. See eval/METHOD.md section 3."
                   ]

  describe "drawLines" $
    it "gives the seed, the sizes, the held-out issues, the guard and each stratum's order, in that order" $ do
      let held =
            HeldOut
              { heldOutSeed = "abc123"
              , heldOutPlan = defaultPlan
              , heldOutFrame = "2026-12-01"
              , heldOutLedger = "2026-12-02"
              , heldOutSizes = Sizes{sizesAccepted = 2, sizesSentBack = 1}
              , heldOutDrawn = PerStratum{forAccepted = [3, 5], forSentBack = [8]}
              , heldOutGuard = [3, 4, 5, 8]
              , heldOutOrder = PerStratum{forAccepted = [5, 3, 6], forSentBack = [8, 9]}
              , heldOutRefused = []
              }
      drawLines held
        `shouldBe` [ "seed: abc123"
                   , "sizes: 2 accepted, 1 sent back"
                   , "held out, accepted: 3, 5"
                   , "held out, sent-back: 8"
                   , "guard: 3, 4, 5, 8"
                   , "order, accepted: 5, 3, 6"
                   , "order, sent-back: 8, 9"
                   ]

  describe "hitText" $
    it "gives the file and line, the held-out number and what matched, with line 0 for a path" $ do
      hitText Hit{hitNumber = 12, hitFile = "docs/a.md", hitLine = 3, hitMatch = "see #12"} `shouldBe` "docs/a.md:3  #12  (see #12)"
      hitText Hit{hitNumber = 7, hitFile = "eval/7/notes.md", hitLine = 0, hitMatch = "eval/7/notes.md"} `shouldBe` "eval/7/notes.md:0  #7  (eval/7/notes.md)"

  describe "reportLines" $ do
    it "gives each stratum's rate to a tenth of a percent with its counts, the overall rate and the catches" $
      reportLines summary
        `shouldBe` [ "agreement, accepted: 66.7% (2 of 3)"
                   , "agreement, sent-back: 100.0% (1 of 1)"
                   , "agreement, overall: 83.3%"
                   , "caught 1 of 2 sent-back milestones"
                   , "Milestone 1: not scored (no step-2 sheets)"
                   ]

    it "says no criteria for a stratum without any, and not computable for an overall rate without one" $
      take 3 (reportLines summary{summarySentBack = agreeing 0 0, summaryOverall = Nothing})
        `shouldBe` ["agreement, accepted: 66.7% (2 of 3)", "agreement, sent-back: no criteria", "agreement, overall: not computable"]

    it "says whether Milestone 1 meets the bar" $
      [line | meets <- [True, False], let line = reportLines summary{summaryM1 = Just (m1Of 102 120 meets)} !! 4]
        `shouldBe` ["Milestone 1: 102 of 120 correct, meets the 85.0% bar", "Milestone 1: 102 of 120 correct, does not meet the 85.0% bar"]

    it "adds the measurement's composition, and each of its problems indented, only when there is one" $ do
      drop 5 (reportLines summary{summaryComposition = Just (madeOf [])})
        `shouldBe` ["measurement: own delivery 2, other grants 3, of which with LocalNet steps the bot ran 1: enough for the Milestone 1 row"]
      drop 5 (reportLines summary{summaryComposition = Just (madeOf ["one problem", "another"])})
        `shouldBe` [ "measurement: own delivery 2, other grants 3, of which with LocalNet steps the bot ran 1: not enough for the Milestone 1 row"
                   , "  one problem"
                   , "  another"
                   ]
