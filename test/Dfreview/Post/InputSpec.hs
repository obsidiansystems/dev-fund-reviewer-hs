-- | Whether a run is refunded: no delivery report found, or the AI review
-- did not run for a chargeable reason. And whether a run made an
-- assessment, and what one without it asks of the board.
module Dfreview.Post.InputSpec (spec) where

import Data.Maybe (isJust)
import Data.Text (Text)
import Dfreview.Post.Input (ReviewData (..), assessmentOf, outcomeOf, wasRefunded)
import Dfreview.Types.Artifacts
  ( AssessArtifact (..)
  , EvidenceArtifact (..)
  , noSpend
  )
import Dfreview.Types.Evidence (Completeness (..))
import Dfreview.Types.Run (Mode (..))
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
    , evidenceStop = False
    , evidenceAiSkipped = Nothing
    , evidenceSpend = noSpend
    }

skipped :: Bool -> Text -> EvidenceArtifact
skipped stop why =
  EvidenceArtifact
    { evidenceCompleteness = Completeness{completenessNoReport = False, completenessItems = [], completenessCriteria = [], completenessChecklist = "1"}
    , evidenceMap = Nothing
    , evidenceStop = stop
    , evidenceAiSkipped = Just why
    , evidenceSpend = noSpend
    }

-- | An evidence check that called the model and let the review go on.
goneOn :: EvidenceArtifact
goneOn = (skipped False ""){evidenceAiSkipped = Nothing}

-- | The artifact of an assess job that made no assessment.
noAssessment :: AssessArtifact
noAssessment = AssessArtifact{assessAssessment = Nothing, assessAiSkipped = Nothing, assessSandboxRefused = Nothing, assessSpend = noSpend}

-- | The artifact of an assess job that made an assessment.
someAssessment :: AssessArtifact
someAssessment = noAssessment{assessAssessment = Just (error "assessment value")}

spec :: Spec
spec = do
  describe "assessmentOf" $
    it "is Nothing when the assess job did not run or made no assessment" $
      map (isJust . assessmentOf . review Nothing) [Nothing, Just noAssessment, Just someAssessment] `shouldBe` [False, False, True]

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

    it "is False with no evidence and an assess that produced an assessment" $
      wasRefunded (review Nothing (Just someAssessment)) `shouldBe` False

  describe "outcomeOf" $
    it "leaves the board as it is when the review went on and no assessment was made" $
      outcomeOf Review (Just goneOn) False `shouldBe` Nothing
