-- | When the job that judges fails instead of judging late, when the comment
-- says that the AI review did not run, though a model was called, and which
-- stop of a model pass it names when the review stopped early.
module Dfreview.Job.AssessSpec (spec) where

import Data.Aeson (eitherDecodeFileStrict')
import Data.Text (Text)
import Data.Time (addUTCTime)
import Dfreview.Job.Assess (didNotRun, stoppedEarly, tooLate)
import Dfreview.Types.Artifacts (PassCost (..), Spend (..))
import Dfreview.Types.Writes (StartArtifact (..))
import Test.Hspec

-- | A pass that got twelve answers from the model, and why it stopped.
passNamed :: Text -> Maybe Text -> PassCost
passNamed name stopped = PassCost{passCostName = name, passCostUsd = 0.5, passCostTurns = 12, passCostStopped = stopped}

spec :: Spec
spec = do
  describe "tooLate" $
    it "stops a job that GitHub runs again after the review's time, and neither a first run after it nor a second one within it" $ do
      start <- eitherDecodeFileStrict' "test/fixtures/eval-run/start.json" >>= either fail pure
      let at attempt seconds = tooLate start attempt (addUTCTime seconds (startDeadline start))
      at (Just "2") 1 `shouldBe` Just "The time of this review is over. `/verify` starts a new one."
      [at (Just "1") 1, at Nothing 1, at (Just "2") 0] `shouldBe` [Nothing, Nothing, Nothing]

  describe "didNotRun" $ do
    let refused = "the model's API answered 401"
        unanswered name why = (passNamed name (Just why)){passCostUsd = 0, passCostTurns = 0}

    it "gives the evidence pass's reason when no pass got an answer from the model" $
      didNotRun (Spend [unanswered "evidence" refused, unanswered "investigate" "time limit"]) `shouldBe` Just refused

    it "gives none when one pass got an answer, before or after one that did not" $ do
      didNotRun (Spend [passNamed "evidence" (Just "cost limit"), unanswered "investigate" refused]) `shouldBe` Nothing
      didNotRun (Spend [unanswered "evidence" refused, passNamed "investigate" Nothing]) `shouldBe` Nothing

    it "gives none when there was no pass" $
      didNotRun (Spend []) `shouldBe` Nothing

  describe "stoppedEarly" $ do
    it "names the first pass's stop before a later pass's" $
      stoppedEarly (Spend [passNamed "investigate" (Just "cost limit"), passNamed "runs" (Just "time limit")])
        `shouldBe` Just "cost limit"

    it "names a later pass's stop, the earliest one, when the first pass ended by itself or did not run" $ do
      stoppedEarly (Spend [passNamed "investigate" Nothing, passNamed "runs" (Just "time limit"), passNamed "refute" (Just "cost limit")])
        `shouldBe` Just "time limit"
      stoppedEarly (Spend [passNamed "refute" (Just "cost limit")])
        `shouldBe` Just "cost limit"

    it "passes over the stop of the evidence pass, which judges no criterion" $ do
      stoppedEarly (Spend [passNamed "evidence" (Just "token limit"), passNamed "investigate" (Just "time limit")])
        `shouldBe` Just "time limit"
      stoppedEarly (Spend [passNamed "evidence" (Just "token limit"), passNamed "investigate" Nothing])
        `shouldBe` Nothing
