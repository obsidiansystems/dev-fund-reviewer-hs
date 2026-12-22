module Dfreview.Eval.RunSpec (spec) where

import Data.Maybe (isJust)
import Data.Text qualified as T
import Dfreview.Eval.Run
import Dfreview.Types.Artifacts (StaticAnalysisArtifact (..))
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Verdict (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Eval.Run" $ do
  it "gives the issue and the cutoff of a record" $ do
    let rec =
          EvalRecord
            { recordIssue = 250
            , recordCutoff = Just "2026-06-30T13:03:42Z"
            , recordChecks = Nothing
            , recordEvidence = Nothing
            , recordAssessment = Nothing
            , recordError = Nothing
            }
    evalRecordIssue rec `shouldBe` 250
    evalRecordCutoff rec `shouldBe` Just "2026-06-30T13:03:42Z"

  it "reads the verdicts the comment posts" $ do
    -- the verify job posted as Can't verify a Met the refute pass never reached
    rec <- readRecord "test/fixtures/eval-run" >>= either (fail . T.unpack) pure
    map verdictVerdict . assessmentVerdicts <$> recordAssessment rec `shouldBe` Just [CannotVerify]

  it "reads the checks of a run an older build made, which list no accounts whose report was not read, as checks with none" $ do
    -- the fixture's checks were written before the checks listed them
    rec <- readRecord "test/fixtures/eval-run" >>= either (fail . T.unpack) pure
    checksUnlinked <$> recordChecks rec `shouldBe` Just []

  describe "cutoffProblem" $ do
    let delivered = Just (read "2026-06-30 13:03:42 UTC")
        cutoff = Just "2026-06-30T13:03:42Z"
        ranUpTo at = EvalRecord{recordIssue = 250, recordCutoff = at, recordChecks = Nothing, recordEvidence = Nothing, recordAssessment = Nothing, recordError = Nothing}
    it "accepts a run cut off where its step 1 was, at the first delivery comment" $
      cutoffProblem delivered cutoff (ranUpTo cutoff) `shouldBe` Nothing

    it "refuses a run that read the issue as it is now, with the reviewers' comments" $
      cutoffProblem delivered Nothing (ranUpTo Nothing) `shouldSatisfy` isJust

    it "refuses a run cut off elsewhere than its step 1" $
      cutoffProblem Nothing cutoff (ranUpTo (Just "2026-07-01T00:00:00Z")) `shouldSatisfy` isJust
