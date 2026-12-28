module Dfreview.Eval.ScoreSpec (spec) where

import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Eval.Frame (Stratum (..))
import Dfreview.Eval.Outcome (Outcome (..), acceptable, agrees)
import Dfreview.Eval.Run (EvalRecord (..))
import Dfreview.Eval.Score
import Dfreview.Eval.Score.M1 (Count (..), M1Counts (..), M1Totals (..), atBar, m1Bar, m1Lines, m1Milestone, m1Totals, percent)
import Dfreview.Eval.Sheet
import Dfreview.Eval.Sheet.Publication (Publication (..))
import Dfreview.Eval.Sheet.Reveal (JudgedLine (..), Judgment (..), Step2 (..), revealSheet)
import Dfreview.Types.Artifacts (EvidenceArtifact (..), Spend (..))
import Dfreview.Types.Claim (ClaimInput (..), Reason (..), Standing (..), Trust (..), VerifiedClaim (..))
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
      caughtBy problem ["A1"] [] [verdict] Nothing
        `shouldBe` Just "Not met on A1"

    it "catches a Partly met" $ do
      let problem = Problem "A1" "half"
          verdict = itemVerdict "A1" Partly
      caughtBy problem ["A1"] [] [verdict] Nothing
        `shouldSatisfy` \case
          Just t -> T.isPrefixOf "Partly met" t
          Nothing -> False

    it "catches a Can't verify whose reason, in a claim that it cites, lies in the delivery" $ do
      let problem = Problem "A1" "private repo"
          caughtCiting cited reason = caughtBy problem ["A1"] [unverified reason] [cannotVerify{verdictClaims = cited}] Nothing
      map (caughtCiting ["c1"]) [PrivateRepository, LoginOrBotWall, NotFoundAfterSearch]
        `shouldBe` replicate 3 (Just "Can't verify on A1")
      caughtCiting ["c1"] NeedsCredentials `shouldBe` Nothing
      caughtCiting ["c2"] PrivateRepository `shouldBe` Nothing

    it "catches a criterion that the evidence check finds without evidence, and names only the verdict where that catches it too" $ do
      let problem = Problem "A1" "no link"
          bare = evidenceWith []
          evidence = Just bare{evidenceCompleteness = (evidenceCompleteness bare){completenessCriteria = [CriterionEvidence "A1" NoEvidence Nothing]}}
      caughtBy problem ["A1"] [] [] evidence `shouldBe` Just "the evidence check finds no evidence for A1"
      caughtBy problem ["A1"] [] [itemVerdict "A1" NotMet] evidence `shouldBe` Just "Not met on A1"

    it "catches an evidence item missing" $ do
      let problem = Problem "EC-08" "no link to the release"
          evidence = evidenceWith [CheckedItem "EC-08" "Release link" Missing True Nothing "add it"]
      caughtBy problem [] [] [] (Just evidence)
        `shouldBe` Just "the evidence check finds EC-08 missing"

    it "catches nothing on a Met or a heads-up" $ do
      let problem = Problem "A1" "fine"
          met = itemVerdict "A1" Met
          headsUp = itemVerdict "A1" HeadsUp
      caughtBy problem ["A1"] [] [met] Nothing `shouldBe` Nothing
      caughtBy problem ["A1"] [] [headsUp] Nothing `shouldBe` Nothing

    it "catches nothing on a checklist item the evidence check found" $ do
      let problem = Problem "EC-08" "fine"
          evidence = evidenceWith [CheckedItem "EC-08" "Release link" Present False Nothing ""]
      caughtBy problem [] [] [] (Just evidence) `shouldBe` Nothing

  describe "flaggedAny" $ do
    it "flags a Not met and a Partly met, and no Met" $
      map (\given -> flaggedAny [] [itemVerdict "A1" given] Nothing) [NotMet, Partly, Met] `shouldBe` [True, True, False]

    it "flags a Can't verify only for a reason that lies in the delivery, as the catch rule does" $ do
      let flaggedWith reason = flaggedAny [unverified reason] [cannotVerify] Nothing
      map flaggedWith [PrivateRepository, NeedsCredentials] `shouldBe` [True, False]

  describe "the Milestone 1 bar" $ do
    it "is met at exactly 85%" $ do
      atBar (Count 102 120) `shouldBe` True
      atBar (Count 101 120) `shouldBe` False
      atBar (Count 17 20) `shouldBe` True
      atBar (Count 16 20) `shouldBe` False
      atBar (Count 0 0) `shouldBe` False

    it "is 0.85" $ m1Bar `shouldBe` 0.85

  describe "m1Milestone" $ do
    it "refuses a step 2 changed after the reveal: a judged line taken out, or the time it recorded" $
      case judgedAs step1 [("verdict:A1", JudgmentWrong), ("evidence:EC-08", JudgmentCorrect)] of
        Left why -> expectationFailure (T.unpack why)
        Right step2 -> do
          m1Milestone step1 step2{step2Lines = drop 1 (step2Lines step2)} measured `shouldSatisfy` isLeft
          m1Milestone step1 step2{step2RevealedAt = "2026-11-01T00:00:00Z"} measured `shouldSatisfy` isLeft

    it "counts as correct a verdict line that agrees with step 1 and an evidence line judged not useful, and a criterion without a verdict as a wrong verdict line" $ do
      let expected = M1Counts{m1CountAll = Count{countCorrect = 2, countTotal = 3}, m1CountVerdicts = Count{countCorrect = 1, countTotal = 2}, m1CountEvidence = Count{countCorrect = 1, countTotal = 1}, m1CountUnjudged = 0}
      countsWith step1 [("verdict:A1", JudgmentCorrect), ("evidence:EC-08", JudgmentNotUseful)] `shouldBe` Right expected

    it "counts a verdict line judged correct as wrong where step 1 does not accept the verdict" $ do
      let notMet = step1{step1Criteria = [criterion "A1" (Just GraderNotMet) (Just True) (Just False), criterion "A2" (Just GraderNotMet) (Just True) (Just False)]}
      m1CountVerdicts <$> countsWith notMet [("verdict:A1", JudgmentCorrect)] `shouldBe` Right Count{countCorrect = 0, countTotal = 2}

    it "counts a line nobody judged in the total, and not as correct" $ do
      let counts = countsWith step1 [("verdict:A1", JudgmentCorrect)]
      m1CountEvidence <$> counts `shouldBe` Right Count{countCorrect = 0, countTotal = 1}
      m1CountUnjudged <$> counts `shouldBe` Right 1

    it "counts a line judged wrong as wrong, a verdict line that agrees with step 1 included" $
      m1CountAll <$> countsWith step1 [("verdict:A1", JudgmentWrong), ("evidence:EC-08", JudgmentWrong)] `shouldBe` Right Count{countCorrect = 0, countTotal = 3}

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

  describe "scoreMilestone" $ do
    it "pairs each criterion of step 1 with the bot's verdict on it, and one without a verdict never agrees" $
      [(criterionScoreId c, criterionScoreBot c, criterionScoreAgree c) | c <- milestoneScoreCriteria (scoreMilestone step1 measured)]
        `shouldBe` [("A1", OutcomeMet, True), ("A2", OutcomeMissing, False)]

    it "asks of a sent-back milestone whether it was caught, and of an accepted one whether it was flagged" $ do
      let sentBack = step1{step1Stratum = Just SentBack, step1Problems = Just [Problem{problemTarget = "EC-08", problemNote = "no release link"}]}
          asked sheet = let s = scoreMilestone sheet measured in (milestoneScoreCaught s, milestoneScoreFlagged s)
      asked sentBack `shouldBe` (Just True, Nothing)
      asked step1 `shouldBe` (Nothing, Just True)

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
    , recordStarter = Nothing
    , recordTeamStaff = False
    , recordChecks = Nothing
    , recordEvidence = Just (evidenceWith [CheckedItem{checkedId = "EC-08", checkedTitle = "Release link", checkedState = Missing, checkedBlocks = True, checkedWhy = Nothing, checkedAsk = "Add a link to the release."}])
    , recordAssessment = Just Assessment{assessmentVerdicts = [itemVerdict "A1" Met], assessmentClaims = [], assessmentModel = "", assessmentStopped = Nothing}
    , recordError = Nothing
    }

-- | Step 2 of a step 1 and the measured run, with the grader's judgment of
-- each line named by its id; a line not named stays unjudged.
judgedAs :: Step1 -> [(Text, Judgment)] -> Either Text Step2
judgedAs sheet marks = do
  let published = Publication{publicationUrl = "https://github.com/example/repo/issues/1#issuecomment-1", publicationAt = read "2026-11-30 00:00:00 UTC"}
  step2 <- revealSheet sheet published measured (read "2026-12-01 00:00:00 UTC") []
  pure step2{step2Lines = [l{judgedLineJudgment = lookup (judgedLineId l) marks} | l <- step2Lines step2]}

-- | The Milestone 1 counts of the measured run against a step 1, with its
-- lines judged by id.
countsWith :: Step1 -> [(Text, Judgment)] -> Either Text M1Counts
countsWith sheet marks = do
  step2 <- judgedAs sheet marks
  m1Milestone sheet step2 measured

-- | A Can't verify on A1 that cites the claim c1.
cannotVerify :: ItemVerdict
cannotVerify = (itemVerdict "A1" CannotVerify){verdictReason = "The review cannot open the repository.", verdictClaims = ["c1"]}

-- | The claim c1, that something could not be verified for this reason.
unverified :: Reason -> VerifiedClaim
unverified reason =
  VerifiedClaim
    { claimId = "c1"
    , claimInput = NotVerifiable reason []
    , claimTrust = Independent
    , claimStanding = Unverifiable
    , claimSummary = ""
    , claimQuote = Nothing
    , claimSources = []
    }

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
