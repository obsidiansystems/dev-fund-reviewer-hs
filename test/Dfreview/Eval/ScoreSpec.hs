module Dfreview.Eval.ScoreSpec (spec) where

import Data.Text qualified as T
import Dfreview.Eval.Draw.Plan (PerStratum (..))
import Dfreview.Eval.Frame (Stratum (..))
import Dfreview.Eval.Outcome (Outcome (..))
import Dfreview.Eval.Run (EvalRecord (..))
import Dfreview.Eval.Score
import Dfreview.Eval.Sheet
import Dfreview.Eval.TestScore (evidenceWith, itemVerdict, measured, step1)
import Dfreview.Types.Artifacts (EvidenceArtifact (..))
import Dfreview.Types.Claim (ClaimInput (..), Reason (..), Standing (..), Trust (..), VerifiedClaim (..))
import Dfreview.Types.Evidence
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Verdict (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Eval.Score" $ do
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
          strata = PerStratum{forAccepted = metricsOf [m | m <- ms, milestoneScoreStratum m == Just Accepted], forSentBack = metricsOf [m | m <- ms, milestoneScoreStratum m == Just SentBack]}
      overallRate weights pooled strata `shouldSatisfy` \case
        Just v -> abs (v - 0.6) < 1e-9
        Nothing -> False
      metricsRate pooled `shouldBe` Just (2 / 3)

    it "falls back to the pooled rate without weights" $ do
      let ms = [MilestoneScore 1 (Just Accepted) [CriterionScore "A1" ["met"] OutcomeMet True] Nothing [] Nothing Nothing]
      overallRate (Weights 0 0) (metricsOf ms) (pure (metricsOf ms)) `shouldBe` Just 1

    it "drops a stratum without weight, and one without criteria" $ do
      let half = metricsOf [MilestoneScore 1 (Just Accepted) [CriterionScore "A1" [] OutcomeMet True, CriterionScore "A2" [] OutcomeMet False] Nothing [] Nothing Nothing]
          whole = metricsOf [MilestoneScore 2 (Just SentBack) [CriterionScore "A1" [] OutcomeMet True] Nothing [] Nothing Nothing]
      overallRate (Weights 4 0) half PerStratum{forAccepted = half, forSentBack = whole} `shouldBe` Just 0.5
      overallRate (Weights 4 1) half PerStratum{forAccepted = half, forSentBack = metricsOf []} `shouldBe` Just 0.5

  describe "metricsOf" $
    it "gives no rate without criteria, and counts the sent-back milestones caught and the accepted ones flagged" $ do
      metricsRate (metricsOf []) `shouldBe` Nothing
      let ms =
            [ MilestoneScore 1 (Just SentBack) [] (Just True) [] Nothing Nothing
            , MilestoneScore 2 (Just SentBack) [] (Just False) [] Nothing Nothing
            , MilestoneScore 3 (Just Accepted) [] Nothing [] (Just True) Nothing
            , MilestoneScore 4 Nothing [] Nothing [] Nothing Nothing
            ]
          m = metricsOf ms
      (metricsMilestones m, metricsSentBack m, metricsCaught m, metricsAccepted m, metricsFlagged m) `shouldBe` (4, 2, 1, 1, 1)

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
      map (caughtCiting ["c1"]) [NeedsCredentials, NeedsBrowser] `shouldBe` [Nothing, Nothing]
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

    it "catches a criterion that the evidence check reads as not delivered" $ do
      let bare = evidenceWith []
          evidence = Just bare{evidenceCompleteness = (evidenceCompleteness bare){completenessCriteria = [CriterionEvidence "A1" NotDelivered Nothing]}}
      caughtBy (Problem "A1" "not there") ["A1"] [] [] evidence `shouldBe` Just "the evidence check reads that A1 was not delivered"

    it "catches nothing on a target that is neither a criterion nor a missing item" $
      caughtBy (Problem "X9" "elsewhere") ["A1"] [] [itemVerdict "A1" NotMet] (Just (evidenceWith [CheckedItem "EC-08" "Release link" Missing True Nothing ""]))
        `shouldBe` Nothing

    it "catches nothing on a checklist item the evidence check found" $ do
      let problem = Problem "EC-08" "fine"
          evidence = evidenceWith [CheckedItem "EC-08" "Release link" Present False Nothing ""]
      caughtBy problem [] [] [] (Just evidence) `shouldBe` Nothing

  describe "verdictCatch and criterionCatch" $ do
    it "words a verdict against the delivery, and none other" $ do
      map (verdictCatch [] . itemVerdict "A1") [NotMet, Partly, Met, HeadsUp, CannotVerify]
        `shouldBe` [Just "Not met", Just "Partly met", Nothing, Nothing, Nothing]
      verdictCatch [unverified LoginOrBotWall] cannotVerify `shouldBe` Just "Can't verify"

    it "words a criterion without evidence or not delivered, and none with evidence" $
      map (criterionCatch . (\state -> CriterionEvidence "A1" state Nothing)) [NoEvidence, NotDelivered, HasEvidence]
        `shouldBe` [Just "the evidence check finds no evidence for A1", Just "the evidence check reads that A1 was not delivered", Nothing]

  describe "flaggedAny" $ do
    it "flags a criterion not delivered, and a missing item whether or not it stops the review" $ do
      let bare = evidenceWith []
          notDelivered = bare{evidenceCompleteness = (evidenceCompleteness bare){completenessCriteria = [CriterionEvidence "A1" NotDelivered Nothing]}}
          optional = evidenceWith [CheckedItem "EC-09" "Demo" Missing False Nothing ""]
      map (flaggedAny [] [itemVerdict "A1" Met] . Just) [notDelivered, optional] `shouldBe` [True, True]

    it "flags nothing without an evidence check when every verdict is Met" $
      flaggedAny [] [itemVerdict "A1" Met] Nothing `shouldBe` False

    it "flags a Not met and a Partly met, and no Met" $
      map (\given -> flaggedAny [] [itemVerdict "A1" given] Nothing) [NotMet, Partly, Met] `shouldBe` [True, True, False]

    it "flags a Can't verify only for a reason that lies in the delivery, as the catch rule does" $ do
      let flaggedWith reason = flaggedAny [unverified reason] [cannotVerify] Nothing
      map flaggedWith [PrivateRepository, NeedsCredentials] `shouldBe` [True, False]

  describe "scoreMilestone" $ do
    it "pairs each criterion of step 1 with the bot's verdict on it, and one without a verdict never agrees" $
      [(criterionScoreId c, criterionScoreBot c, criterionScoreAgree c) | c <- milestoneScoreCriteria (scoreMilestone step1 measured)]
        `shouldBe` [("A1", OutcomeMet, True), ("A2", OutcomeMissing, False)]

    it "asks of a sent-back milestone whether it was caught, and of an accepted one whether it was flagged" $ do
      let sentBack = step1{step1Stratum = Just SentBack, step1Problems = Just [Problem{problemTarget = "EC-08", problemNote = "no release link"}]}
          asked sheet = let s = scoreMilestone sheet measured in (milestoneScoreCaught s, milestoneScoreFlagged s)
      asked sentBack `shouldBe` (Just True, Nothing)
      asked step1 `shouldBe` (Nothing, Just True)

    it "asks a milestone in neither stratum neither whether it was caught nor whether it was flagged" $ do
      let s = scoreMilestone step1{step1Stratum = Nothing} measured
      (milestoneScoreCaught s, milestoneScoreFlagged s) `shouldBe` (Nothing, Nothing)

    it "takes every criterion as without a verdict when the run left no verdicts" $
      [(criterionScoreBot c, criterionScoreAgree c) | c <- milestoneScoreCriteria (scoreMilestone step1 measured{recordAssessment = Nothing})]
        `shouldBe` [(OutcomeMissing, False), (OutcomeMissing, False)]

    it "catches and flags only by the verdicts when the run left no evidence check" $ do
      let sentBack = step1{step1Stratum = Just SentBack, step1Problems = Just [Problem "EC-08" "no release link", Problem "A2" "not done"]}
          noEvidence = measured{recordEvidence = Nothing}
          notMet = noEvidence{recordAssessment = (\a -> a{assessmentVerdicts = [itemVerdict "A2" NotMet]}) <$> recordAssessment noEvidence}
      milestoneScoreCaughtBy (scoreMilestone sentBack noEvidence) `shouldBe` []
      milestoneScoreCaughtBy (scoreMilestone sentBack notMet) `shouldBe` ["Not met on A2"]
      map (milestoneScoreFlagged . scoreMilestone step1) [noEvidence, notMet] `shouldBe` [Just False, Just True]

    it "keeps why the run failed" $
      milestoneScoreError (scoreMilestone step1 measured{recordError = Just "the run failed"}) `shouldBe` Just "the run failed"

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
