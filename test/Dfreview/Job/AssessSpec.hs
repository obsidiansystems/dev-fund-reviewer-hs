-- | When the job that judges fails instead of judging late, when the review
-- counts as one without a verdict though a model was called, and which stop
-- of a model pass it names.
module Dfreview.Job.AssessSpec (spec) where

import Data.Aeson (eitherDecodeFileStrict')
import Data.Text (Text)
import Data.Time (addUTCTime)
import Dfreview.Job.Assess (stoppedEarly, tooLate, withoutVerdict)
import Dfreview.Types.Artifacts (PassCost (..), Spend (..))
import Dfreview.Types.Verdict (ItemVerdict (..), Refutation (..), Verdict (..))
import Dfreview.Types.Writes (StartArtifact (..))
import Test.Hspec

-- | A pass that got twelve answers from the model, and why it stopped.
passNamed :: Text -> Maybe Text -> PassCost
passNamed name stopped = PassCost{passCostName = name, passCostUsd = 0.5, passCostTurns = 12, passCostStopped = stopped}

-- | A verdict, and what the refute pass said of it.
verdict :: Maybe Refutation -> ItemVerdict
verdict refutation =
  ItemVerdict
    { verdictItem = "D1"
    , verdictVerdict = Met
    , verdictReason = "The README shows it."
    , verdictChecked = Nothing
    , verdictClaims = ["abc123"]
    , verdictRefutation = refutation
    }

spec :: Spec
spec = do
  describe "tooLate" $
    it "stops a job that GitHub runs again after the review's time, and neither a first run after it nor a second one within it" $ do
      start <- eitherDecodeFileStrict' "test/fixtures/eval-run/start.json" >>= either fail pure
      let at attempt seconds = tooLate start attempt (addUTCTime seconds (startDeadline start))
      at (Just "2") 1 `shouldBe` Just "The time of this review is over. `/verify` starts a new one."
      [at (Just "1") 1, at Nothing 1, at (Just "2") 0] `shouldBe` [Nothing, Nothing, Nothing]

  describe "withoutVerdict" $ do
    let refused = "the model's API answered 401"
        unanswered name why = (passNamed name (Just why)){passCostUsd = 0, passCostTurns = 0}

    it "gives the reason of the first pass that judges when the model answered none, whether or not it answered the evidence pass" $
      [withoutVerdict (Spend [evidence, unanswered "investigate" refused]) [] | evidence <- [unanswered "evidence" "time limit", passNamed "evidence" Nothing]]
        `shouldBe` [Just refused, Just refused]

    it "gives the reason also when a verdict was given and the refute pass tried to disprove none" $
      withoutVerdict (Spend [passNamed "investigate" Nothing, unanswered "refute" refused]) [verdict Nothing] `shouldBe` Just refused

    it "gives none once the refute pass has tried to disprove one, or when no pass was stopped" $ do
      withoutVerdict (Spend [passNamed "investigate" (Just "cost limit"), passNamed "refute" Nothing]) [verdict Nothing, verdict (Just Confirmed)] `shouldBe` Nothing
      [withoutVerdict (Spend passes) given | passes <- [[passNamed "investigate" Nothing], []], given <- [[verdict Nothing], []]] `shouldBe` replicate 4 Nothing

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
