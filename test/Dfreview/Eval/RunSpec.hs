module Dfreview.Eval.RunSpec (spec) where

import Dfreview.Eval.Run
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
