-- | Whether a run is refunded: no delivery report found, or the AI review
-- did not run for a chargeable reason. And whether a run made an
-- assessment, what the comment says of one without it, what such a run asks
-- of the board, whether the review read a report, which claims are checked
-- again, and which model looked for the evidence.
module Dfreview.Post.InputSpec (spec, goneOn, noAssessment) where

import Data.Aeson (eitherDecodeFileStrict')
import Data.Maybe (isJust)
import Data.Text (Text)
import Dfreview.MonthlyTotalsSpec (costing)
import Dfreview.Post.Input (ReviewData (..), assessmentOf, claimsToReread, evidenceReader, outcomeOf, reportRead, unjudged, wasRefunded)
import Dfreview.Post.RenderSpec (claim, deciding, unfinished)
import Dfreview.Types.Artifacts
  ( AssessArtifact (..)
  , EvidenceArtifact (..)
  , PassCost (..)
  , Spend (..)
  , StaticAnalysisArtifact (..)
  , noSpend
  )
import Dfreview.Types.Claim (VerifiedClaim (..))
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), DroppedAsk (..), EvidenceMap (..), ItemState (..))
import Dfreview.Types.Milestone (Context (..))
import Dfreview.Types.Run (Mode (..))
import Dfreview.Types.Verdict (Assessment (..))
import Dfreview.Types.Writes (BoardOutcome (..))
import Test.Hspec

-- | A minimal ReviewData with the two optional fields under test varied by
-- the caller; everything else is irrelevant to 'wasRefunded'.
review :: Maybe EvidenceArtifact -> Maybe AssessArtifact -> ReviewData
review ev assess =
  ReviewData
    { reviewStart = error "wasRefunded does not read reviewStart"
    , reviewChecks = error "wasRefunded does not read reviewChecks"
    , reviewEvidence = ev
    , reviewInvestigate = Nothing
    , reviewAssess = assess
    , reviewResult = Nothing
    , reviewSandboxNote = Nothing
    , reviewLogs = []
    , reviewBoard = Nothing
    , reviewDailyRuns = 1
    }

noReport :: EvidenceArtifact
noReport =
  EvidenceArtifact
    { evidenceCompleteness = Completeness{completenessNoReport = True, completenessItems = [], completenessCriteria = [], completenessChecklist = "1"}
    , evidenceMap = Nothing
    , evidenceModel = Nothing
    , evidenceStop = False
    , evidenceAiSkipped = Nothing
    , evidenceSpend = noSpend
    }

skipped :: Bool -> Text -> EvidenceArtifact
skipped stop why =
  EvidenceArtifact
    { evidenceCompleteness = Completeness{completenessNoReport = False, completenessItems = [], completenessCriteria = [], completenessChecklist = "1"}
    , evidenceMap = Nothing
    , evidenceModel = Nothing
    , evidenceStop = stop
    , evidenceAiSkipped = Just why
    , evidenceSpend = noSpend
    }

-- | An evidence check that called the model and let the review go on.
goneOn :: EvidenceArtifact
goneOn = (skipped False ""){evidenceAiSkipped = Nothing, evidenceModel = Just "claude-opus-5-5"}

-- | The artifact of an assess job that made no assessment.
noAssessment :: AssessArtifact
noAssessment = AssessArtifact{assessAssessment = Nothing, assessAiSkipped = Nothing, assessSandboxRefused = Nothing, assessSpend = noSpend}

-- | An assess job without an assessment after the evidence pass, which
-- judges nothing, had ten answers from the model and the next pass this many.
stoppedAfter :: Int -> AssessArtifact
stoppedAfter turns = noAssessment{assessSpend = Spend [pass "evidence" 10, pass "investigate" turns]}
  where
    pass name answers = PassCost{passCostName = name, passCostUsd = 0.5, passCostTurns = answers, passCostStopped = Just "the model's API answered 529"}

-- | The artifact of an assess job that made an assessment.
someAssessment :: AssessArtifact
someAssessment = noAssessment{assessAssessment = Just (error "assessment value")}

spec :: Spec
spec = do
  describe "assessmentOf" $
    it "is Nothing when the assess job did not run or made no assessment" $
      map (isJust . assessmentOf . review Nothing) [Nothing, Just noAssessment, Just someAssessment] `shouldBe` [False, False, True]

  describe "claimsToReread" $
    it "gives the claims of the assessment, then those that the dropped asks cite, in their order, also when the review has only one of the two or neither" $ do
      let item = CheckedItem{checkedId = "EC-12", checkedTitle = "", checkedState = Present, checkedBlocks = False, checkedWhy = Nothing, checkedAsk = ""}
          dropping =
            unfinished
              { evidenceMapClaims = [claim{claimId = ident} | ident <- ["c2", "c3", "c4"]]
              , evidenceMapDropped = [DroppedAsk{droppedItem = "EC-12", droppedReason = "", droppedClaims = ["c4", "c2"]}]
              }
          judged = Assessment{assessmentVerdicts = [], assessmentClaims = [claim{claimId = "c1"}], assessmentModel = "", assessmentStopped = Nothing}
          evidences = [Nothing, Just (deciding (Just dropping) [item] [])]
          assesses = [Nothing, Just noAssessment{assessAssessment = Just judged}]
      [map claimId (claimsToReread (review evidence assess)) | evidence <- evidences, assess <- assesses]
        `shouldBe` [[], ["c1"], ["c4", "c2"], ["c1", "c4", "c2"]]

  describe "reportRead" $
    it "holds when the review read a comment of the delivery report, and not when it read none" $ do
      checks <- eitherDecodeFileStrict' "test/fixtures/eval-run/checks.json" >>= either fail pure
      let readWith report = reportRead (review Nothing Nothing){reviewChecks = checks{checksContext = (checksContext checks){contextDelivery = report}}}
      map readWith [[error "a comment of the report"], []] `shouldBe` [True, False]

  describe "wasRefunded" $ do
    it "is False with no evidence and no assess" $
      wasRefunded (review Nothing Nothing) `shouldBe` False

    it "is True when the evidence reports no delivery comment" $
      wasRefunded (review (Just noReport) Nothing) `shouldBe` True

    it "is True when the AI was skipped for a non-blank reason and the evidence did not stop" $
      wasRefunded (review (Just (skipped False "rate-limited")) Nothing) `shouldBe` True

    it "is False when the AI-skip reason is blank whitespace" $
      wasRefunded (review (Just (skipped False "  ")) Nothing) `shouldBe` False

    it "is False when the evidence check itself requested the stop" $
      wasRefunded (review (Just (skipped True "rate-limited")) Nothing) `shouldBe` False

    it "is True with no evidence and an assess that produced no assessment" $
      wasRefunded (review Nothing (Just noAssessment)) `shouldBe` True

    it "is True when the evidence check called the model and the assess produced no assessment" $
      wasRefunded (review (Just goneOn) (Just noAssessment)) `shouldBe` True

    it "is True when the model answered no pass that judges, and False when it answered one and the review still has no assessment" $
      map (wasRefunded . review (Just goneOn) . Just . stoppedAfter) [0, 1] `shouldBe` [True, False]

    it "is False with no evidence and an assess that produced an assessment" $
      wasRefunded (review Nothing (Just someAssessment)) `shouldBe` False

  describe "evidenceReader" $
    it "names the model of the evidence check only when it answered" $ do
      let answering turns = goneOn{evidenceSpend = Spend [(costing 0.1){passCostTurns = turns}]}
      map (evidenceReader . (`review` Nothing)) [Nothing, Just noReport, Just (answering 0), Just (answering 1)]
        `shouldBe` [Nothing, Nothing, Nothing, Just "claude-opus-5-5"]

  describe "unjudged" $
    it "says that a review without a verdict did not run, or did not finish once the model had answered a pass that judges" $
      map (unjudged . review (Just goneOn)) [Nothing, Just noAssessment, Just (stoppedAfter 0), Just (stoppedAfter 1)]
        `shouldBe` ["did not run", "did not run", "did not run", "did not finish"]

  describe "outcomeOf" $ do
    it "moves nothing for a measurement, whether the evidence check stopped or an assessment was made" $
      [outcomeOf Measure evidence assessed | evidence <- [Nothing, Just goneOn, Just stopped], assessed <- [False, True]]
        `shouldBe` replicate 6 Nothing

    it "wants the evidence-incomplete column when the evidence check stopped, even with an assessment" $
      [outcomeOf Review (Just stopped) assessed | assessed <- [False, True]]
        `shouldBe` replicate 2 (Just EvidenceIncomplete)

    it "wants the review-posted column when an assessment was made, with or without an evidence check" $
      [outcomeOf Review evidence True | evidence <- [Nothing, Just goneOn]]
        `shouldBe` replicate 2 (Just ReviewPosted)

    it "leaves the board as it is when the review went on and no assessment was made" $
      outcomeOf Review (Just goneOn) False `shouldBe` Nothing
  where
    stopped = goneOn{evidenceStop = True}
