module Dfreview.Eval.ScoreSpec (spec) where

import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Eval.Frame (Stratum (..))
import Dfreview.Eval.Outcome (Outcome (..), acceptable, agrees)
import Dfreview.Eval.Run (EvalRecord (..))
import Dfreview.Eval.Score
import Dfreview.Eval.Score.M1 (Count (..), atBar, m1Bar, m1Milestone)
import Dfreview.Eval.Sheet
import Dfreview.Eval.Sheet.Publication (Publication (..))
import Dfreview.Eval.Sheet.Reveal (JudgedLine (..), Judgment (..), Step2 (..), revealSheet)
import Dfreview.Types.Artifacts (EvidenceArtifact (..), Spend (..))
import Dfreview.Types.Evidence
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Verdict (..))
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
      overallRate weights pooled accepted sentBack `shouldSatisfy` \case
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
      caughtBy problem ["A1"] [verdict] Nothing
        `shouldBe` Just "Not met on A1"

    it "catches a Partly met" $ do
      let problem = Problem "A1" "half"
          verdict = itemVerdict "A1" Partly
      caughtBy problem ["A1"] [verdict] Nothing
        `shouldSatisfy` \case
          Just t -> T.isPrefixOf "Partly met" t
          Nothing -> False

    it "catches a Can't verify whose reason lies in the delivery" $ do
      let problem = Problem "A1" "private repo"
          verdict = (itemVerdict "A1" CannotVerify){verdictReason = "Can't verify. PRIVATE_REPOSITORY: the repository is private"}
      caughtBy problem ["A1"] [verdict] Nothing
        `shouldBe` Just "Can't verify on A1"

    it "catches an evidence item missing" $ do
      let problem = Problem "EC-08" "no link to the release"
          evidence = evidenceWith [CheckedItem "EC-08" "Release link" Missing True Nothing "add it"]
      caughtBy problem [] [] (Just evidence)
        `shouldBe` Just "the evidence check finds EC-08 missing"

    it "catches nothing on a Met or a heads-up" $ do
      let problem = Problem "A1" "fine"
          met = itemVerdict "A1" Met
          headsUp = itemVerdict "A1" HeadsUp
      caughtBy problem ["A1"] [met] Nothing `shouldBe` Nothing
      caughtBy problem ["A1"] [headsUp] Nothing `shouldBe` Nothing

    it "catches nothing on a checklist item the evidence check found" $ do
      let problem = Problem "EC-08" "fine"
          evidence = evidenceWith [CheckedItem "EC-08" "Release link" Present False Nothing ""]
      caughtBy problem [] [] (Just evidence) `shouldBe` Nothing

  describe "the Milestone 1 bar" $ do
    it "is met at exactly 85%" $ do
      atBar (Count 102 120) `shouldBe` True
      atBar (Count 101 120) `shouldBe` False
      atBar (Count 17 20) `shouldBe` True
      atBar (Count 16 20) `shouldBe` False
      atBar (Count 0 0) `shouldBe` False

    it "is 0.85" $ m1Bar `shouldBe` 0.85

  describe "m1Milestone" $
    it "refuses a step 2 changed after the reveal: a judged line taken out, or the time it recorded" $
      case judgedAs [("verdict:A1", JudgmentWrong), ("evidence:EC-08", JudgmentCorrect)] of
        Left why -> expectationFailure (T.unpack why)
        Right step2 -> do
          m1Milestone step1 step2{step2Lines = drop 1 (step2Lines step2)} measured `shouldSatisfy` isLeft
          m1Milestone step1 step2{step2RevealedAt = "2026-11-01T00:00:00Z"} measured `shouldSatisfy` isLeft

  describe "summarize" $ do
    it "reports the catch share and the weighted overall" $ do
      let ms =
            [ MilestoneScore 1 (Just SentBack) [CriterionScore "A1" ["met"] OutcomeMet True] (Just True) ["Not met on A1"] Nothing Nothing
            , MilestoneScore 2 (Just SentBack) [CriterionScore "A1" ["met"] OutcomeMet True] (Just False) [] Nothing Nothing
            ]
          s = summarize (Weights 3 2) ms
      summaryCaught s `shouldBe` (1, 2)
      summaryOverall s `shouldSatisfy` \case
        Just v -> v > 0.9
        Nothing -> False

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
    , step1Criteria = [criterion "A1" (Just GraderMet) (Just True) (Just False), criterion "A2" (Just GraderNotMet) (Just True) (Just False)]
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
    , recordChecks = Nothing
    , recordEvidence = Just (evidenceWith [CheckedItem{checkedId = "EC-08", checkedTitle = "Release link", checkedState = Missing, checkedBlocks = True, checkedWhy = Nothing, checkedAsk = "Add a link to the release."}])
    , recordAssessment = Just Assessment{assessmentVerdicts = [itemVerdict "A1" Met], assessmentClaims = [], assessmentModel = "", assessmentStopped = Nothing}
    , recordError = Nothing
    }

-- | Step 2 of 'step1' and the measured run, with the grader's judgment of
-- each line named by its id; a line not named stays unjudged.
judgedAs :: [(Text, Judgment)] -> Either Text Step2
judgedAs marks = do
  let published = Publication{publicationUrl = "https://github.com/example/repo/issues/1#issuecomment-1", publicationAt = read "2026-11-30 00:00:00 UTC"}
  step2 <- revealSheet step1 published measured (read "2026-12-01 00:00:00 UTC") []
  pure step2{step2Lines = [l{judgedLineJudgment = lookup (judgedLineId l) marks} | l <- step2Lines step2]}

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
