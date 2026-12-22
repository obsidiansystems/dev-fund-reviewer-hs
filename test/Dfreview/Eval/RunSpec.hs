module Dfreview.Eval.RunSpec (spec) where

import Data.Maybe (isJust)
import Data.Text qualified as T
import Dfreview.Eval.Run
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Verdict (..))
import Test.Hspec

-- | The record of a run folder.
recordIn :: FilePath -> IO EvalRecord
recordIn dir = readRecord dir >>= either (fail . T.unpack) pure

spec :: Spec
spec = describe "Dfreview.Eval.Run" $ do
  it "gives the issue and the cutoff of a record" $ do
    let rec =
          EvalRecord
            { recordIssue = 250
            , recordCutoff = Just "2026-06-30T13:03:42Z"
            , recordStarter = Nothing
            , recordTeamStaff = False
            , recordChecks = Nothing
            , recordEvidence = Nothing
            , recordAssessment = Nothing
            , recordError = Nothing
            }
    evalRecordIssue rec `shouldBe` 250
    evalRecordCutoff rec `shouldBe` Just "2026-06-30T13:03:42Z"

  it "reads the verdicts the comment posts" $ do
    -- the verify job posted as Can't verify a Met the refute pass never reached
    rec <- recordIn "test/fixtures/eval-run"
    map verdictVerdict . assessmentVerdicts <$> recordAssessment rec `shouldBe` Just [CannotVerify]

  it "takes a start that does not record whether staff of either team started the run as one that cannot show that none did" $ do
    -- the fixture's start was written before the start recorded it
    rec <- recordIn "test/fixtures/eval-run"
    recordTeamStaff rec `shouldBe` True

  describe "cutoffProblem" $ do
    let delivered = Just (read "2026-06-30 13:03:42 UTC")
        cutoff = Just "2026-06-30T13:03:42Z"
        ranUpTo at = EvalRecord{recordIssue = 250, recordCutoff = at, recordStarter = Nothing, recordTeamStaff = False, recordChecks = Nothing, recordEvidence = Nothing, recordAssessment = Nothing, recordError = Nothing}
    it "accepts a run cut off where its step 1 was, at the first delivery comment" $
      cutoffProblem delivered cutoff (ranUpTo cutoff) `shouldBe` Nothing

    it "refuses a run that read the issue as it is now, with the reviewers' comments" $
      cutoffProblem delivered Nothing (ranUpTo Nothing) `shouldSatisfy` isJust

    it "refuses a run cut off elsewhere than its step 1" $
      cutoffProblem Nothing cutoff (ranUpTo (Just "2026-07-01T00:00:00Z")) `shouldSatisfy` isJust
