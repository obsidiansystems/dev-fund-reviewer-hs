-- | What a consumer notices of the passes: the pure end of the assessment
-- makes Can't verify of every verdict the refute pass never checked and of
-- every criterion it never reached, and keeps only the claims cited; and
-- the runs pass refuses a verdict change that cites no run.
module Dfreview.Agent.PassesSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Dfreview.Agent.Passes (finishAssessment, notReached, notRefuted)
import Dfreview.Agent.Tools.Decide (runsRefusal)
import Dfreview.Types.Check (Check (..), Severity (..), Status (..), findingId)
import Dfreview.Types.Claim (ClaimInput (..), Standing (..), Trust (..), VerifiedClaim (..))
import Dfreview.Types.Milestone (Criterion (..), CriterionKind (..))
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Refutation (..), Verdict (..))
import Test.Hspec

spec :: Spec
spec = do
  describe "finishAssessment" $ do
    it "makes Can't verify of a verdict the refute pass never checked" $ do
      let assessment = finishAssessment criteria claims (Map.fromList [("D1", draft "D1" Met)]) "model" Nothing
      case assessmentVerdicts assessment of
        (verdict : _) -> do
          verdictItem verdict `shouldBe` "D1"
          verdictVerdict verdict `shouldBe` CannotVerify
          verdictReason verdict `shouldBe` notRefuted
        [] -> expectationFailure "expected a verdict"

    it "keeps a verdict the refute pass confirmed" $ do
      let confirmed = (draft "D1" Met) {verdictRefutation = Just Confirmed}
          assessment = finishAssessment criteria claims (Map.fromList [("D1", confirmed)]) "model" Nothing
       in case assessmentVerdicts assessment of
            (verdict : _) -> verdictVerdict verdict `shouldBe` Met
            [] -> expectationFailure "expected a verdict"

    it "makes Can't verify of a criterion no pass reached" $ do
      let confirmed = (draft "D1" Met) {verdictRefutation = Just Confirmed}
          assessment = finishAssessment criteria claims (Map.fromList [("D1", confirmed)]) "model" Nothing
      case assessmentVerdicts assessment of
        [_, verdict] -> do
          verdictItem verdict `shouldBe` "A1"
          verdictReason verdict `shouldBe` notReached
        _ -> expectationFailure "expected two verdicts"

    it "keeps only the claims the verdicts cite" $ do
      let confirmed = (draft "D1" Met) {verdictRefutation = Just Confirmed, verdictClaims = ["c1"]}
          assessment = finishAssessment criteria claims (Map.fromList [("D1", confirmed)]) "model" Nothing
      map claimId (assessmentClaims assessment) `shouldBe` ["c1"]

    it "carries the stop reason of a pass into the assessment" $ do
      let confirmed = (draft "D1" Met) {verdictRefutation = Just Confirmed}
          assessment = finishAssessment criteria claims (Map.fromList [("D1", confirmed)]) "model" (Just "cost limit")
      assessmentStopped assessment `shouldBe` Just "cost limit"

  describe "runsRefusal" $ do
    it "refuses a verdict change that cites no run" $
      runsRefusal checks claims standing (revised [claimId observed]) `shouldSatisfy` refused

    it "allows a verdict change that cites a RUN_RESULT claim" $
      runsRefusal checks claims standing (revised [claimId runResult]) `shouldBe` Nothing

    it "allows a verdict change that cites an MS-RUN code check" $
      runsRefusal checks claims standing (revised [claimId msRun]) `shouldBe` Nothing

    it "allows a change to an item the earlier pass gave no verdict" $
      runsRefusal checks claims standing ((revised [claimId observed]) {verdictItem = "A1"}) `shouldBe` Nothing

refused :: Maybe Text -> Bool
refused = \case
  Just _ -> True
  Nothing -> False

criteria :: [Criterion]
criteria =
  [ Criterion "D1" Deliverable "The widget works." 1
  , Criterion "A1" Acceptance "The tests pass." 2
  ]

claims :: Map.Map Text VerifiedClaim
claims = Map.fromList [(claimId c, c) | c <- [observed, runResult, msRun]]

claim :: Text -> ClaimInput -> Trust -> Standing -> VerifiedClaim
claim ident input trust standing' =
  VerifiedClaim
    { claimId = ident
    , claimInput = input
    , claimTrust = trust
    , claimStanding = standing'
    , claimSummary = "read"
    , claimQuote = Nothing
    , claimSources = []
    }

observed, runResult, msRun :: VerifiedClaim
observed = claim "c1" (TextAtRef "acme/widget" "src/main.rs" 1 2) Harness Observed
runResult = claim "c2" (RunResult "a1") Harness Observed
msRun = claim "c3" (CodeCheck (findingId runCheck)) Harness Observed

runCheck :: Check
runCheck =
  Check
    { checkRule = "MS-RUN"
    , checkStatus = Pass
    , checkSubject = "acme/widget@a1b2c3"
    , checkDetail = "the run passed"
    , checkSeverity = Info
    , checkUrl = Nothing
    , checkLine = Nothing
    , checkCode = Nothing
    , checkAtGuess = False
    , checkTests = Nothing
    }

checks :: [Check]
checks = [runCheck]

standing :: Map.Map Text ItemVerdict
standing = Map.fromList [("D1", draft "D1" Met)]

draft :: Text -> Verdict -> ItemVerdict
draft item verdict =
  ItemVerdict
    { verdictItem = item
    , verdictVerdict = verdict
    , verdictReason = "the source says what it says"
    , verdictChecked = Nothing
    , verdictClaims = [claimId observed]
    , verdictRefutation = Nothing
    }

revised :: [Text] -> ItemVerdict
revised cited = (draft "D1" NotMet) {verdictClaims = cited}
