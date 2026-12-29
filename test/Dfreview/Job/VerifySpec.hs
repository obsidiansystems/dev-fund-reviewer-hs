-- | The pure parts of the verify job: whether a run is a measurement, the
-- verdicts written for the eval, and the state the comment carries.
module Dfreview.Job.VerifySpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Job.Verify (isMeasurement, nextState, postedAssessment)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.RenderSpec (claim, confirming, review, verdict)
import Dfreview.Text (showText)
import Dfreview.Types.Artifacts (AssessArtifact (..), EvidenceArtifact (..))
import Dfreview.Types.Claim (VerifiedClaim (..))
import Dfreview.Types.Evidence (Completeness (..))
import Dfreview.Types.Milestone (IssueState (..))
import Dfreview.Types.Run (Mode (..), RunInfo (..), Trigger (..))
import Dfreview.Types.State (BotState (..), RunEntry (..), emptyState)
import Dfreview.Types.Verdict (Assessment (..), Verdict (..))
import Dfreview.Types.Writes (StartArtifact (..))
import Test.Hspec

-- | A review of an open issue by run 3, with one verdict.
aReview :: ReviewData
aReview = review Open [verdict "A1" Met "The SDK is published."]

-- | The review, in this mode.
inMode :: Mode -> ReviewData -> ReviewData
inMode mode r = r{reviewStart = start{startRun = (startRun start){runMode = mode}}}
  where
    start = reviewStart r

-- | The review, whose start's state records these logins as tagged and
-- run 3 as charged.
withState :: [Text] -> ReviewData -> ReviewData
withState tagged r = r{reviewStart = start{startState = (emptyState 12){stateTagged = tagged, stateRuns = [thisRun]}}}
  where
    start = reviewStart r
    thisRun = RunEntry 3 (UTCTime (fromGregorian 2026 1 1) 0) (Just "alice") ByCommand True False

-- | The review, whose evidence check found no delivery report.
withoutReport :: ReviewData -> ReviewData
withoutReport r = r{reviewEvidence = noReport <$> reviewEvidence r}
  where
    noReport e = e{evidenceCompleteness = (evidenceCompleteness e){completenessNoReport = True}}

-- | Whether the state refunds run 3.
refunded :: BotState -> [Bool]
refunded state = [entryRefunded entry | entry <- stateRuns state, entryRun entry == 3]

spec :: Spec
spec = describe "Dfreview.Job.Verify" $ do
  describe "isMeasurement" $
    it "holds for a measurement that moves nothing on the board, and for no review" $ do
      let unmoved = aReview{reviewBoard = Nothing}
      [isMeasurement (inMode mode r) | mode <- [Review, Measure], r <- [unmoved, aReview]]
        `shouldBe` [False, False, True, False]

  describe "postedAssessment" $ do
    it "keeps the passes' model, with the rechecked verdicts and the claims the second read confirmed" $ do
      let confirmed = [verdict "A1" HeadsUp "Look at the release."]
          other = claim{claimId = "def456"}
          posted = postedAssessment aReview (confirming [claim, other] confirmed)
      (assessmentModel posted, assessmentVerdicts posted, map claimId (assessmentClaims posted))
        `shouldBe` ("test-model", confirmed, ["abc123", "def456"])

    it "is an empty assessment, with the rechecked verdicts and claims, when the passes made none" $ do
      let noAssessment = aReview{reviewAssess = (\a -> a{assessAssessment = Nothing}) <$> reviewAssess aReview}
          confirmed = [verdict "A1" Met "The SDK is published."]
      postedAssessment noAssessment (confirming [claim] confirmed)
        `shouldBe` Assessment{assessmentVerdicts = confirmed, assessmentClaims = [claim], assessmentModel = "", assessmentStopped = Nothing}

    it "posts no claim the second read did not confirm" $
      assessmentClaims (postedAssessment aReview Rechecked{recheckedVerdicts = [], recheckedClaims = Map.empty, recheckedDropped = [], recheckedChecks = []})
        `shouldBe` []

  describe "nextState" $ do
    it "records this run and the hash of the report the checks read" $ do
      let state = nextState aReview []
      (stateLastRun state, stateReportHash state) `shouldBe` (Just 3, Just "hash")

    it "adds this run's tags after the earlier ones, each login once" $
      stateTagged (nextState (withState ["a", "b"] aReview) ["b", "c", "a"]) `shouldBe` ["a", "b", "c"]

    it "keeps at most a hundred tagged logins, the earliest first" $ do
      let tagged = stateTagged (nextState (withState ["first"] aReview) [showText n | n <- [1 .. 200 :: Int]])
      (length tagged, take 2 tagged) `shouldBe` (100, ["first", "1"])

    it "charges a run that read a report and made an assessment" $
      refunded (nextState (withState [] aReview) []) `shouldBe` [False]

    it "refunds a run that found no delivery report" $
      refunded (nextState (withState [] (withoutReport aReview)) []) `shouldBe` [True]
