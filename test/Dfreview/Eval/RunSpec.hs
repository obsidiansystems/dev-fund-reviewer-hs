module Dfreview.Eval.RunSpec (spec) where

import Data.Text qualified as T
import Dfreview.Eval.Run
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
