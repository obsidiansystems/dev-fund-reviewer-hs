-- | The pure part of the second read: which verdicts stand on the claims
-- that survived it, and what a verdict that lost one says instead.
module Dfreview.Post.RecheckSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Dfreview.Post.Recheck
import Dfreview.Types.Claim (ClaimInput (..), Standing (..), Trust (..), VerifiedClaim (..))
import Dfreview.Types.Milestone (Criterion (..), CriterionKind (..))
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Refutation (..), Verdict (..))
import Test.Hspec

criterion :: Criterion
criterion = Criterion {criterionId = "A1", criterionKind = Acceptance, criterionText = "The tool runs.", criterionLine = 1}

claim :: VerifiedClaim
claim =
  VerifiedClaim
    { claimId = "abc123"
    , claimInput = TextAtRef "example/repo" "README.md" 1 2
    , claimTrust = Harness
    , claimStanding = Observed
    , claimSummary = "README.md says it runs"
    , claimQuote = Nothing
    , claimSources = ["https://example.test/readme"]
    }

verdict :: Maybe Refutation -> ItemVerdict
verdict refutation =
  ItemVerdict
    { verdictItem = "A1"
    , verdictVerdict = Met
    , verdictReason = "The README shows the command."
    , verdictChecked = Nothing
    , verdictClaims = ["abc123"]
    , verdictRefutation = refutation
    }

assessment :: Assessment
assessment = Assessment {assessmentVerdicts = [verdict (Just Confirmed)], assessmentClaims = [claim], assessmentModel = "test-model", assessmentStopped = Nothing}

recheckWith :: [VerifiedClaim] -> [Dropped] -> [ItemVerdict]
recheckWith passed dropped =
  recheckedVerdicts $
    applyRecheck [criterion] (assessment {assessmentVerdicts = [verdict (Just Confirmed)]}) (Map.fromList [(claimId c, c) | c <- passed]) dropped

spec :: Spec
spec = do
  describe "applyRecheck" $ do
    it "keeps a confirmed Met whose claim passed" $
      case recheckWith [claim] [] of
        [kept] -> verdictVerdict kept `shouldBe` Met
        other -> expectationFailure ("expected one verdict, got " <> show (length other))

    it "demotes a verdict whose claim was dropped, naming the claim" $
      case recheckWith [] [Dropped "abc123" "the source changed"] of
        [demoted] -> do
          verdictVerdict demoted `shouldBe` CannotVerify
          verdictReason demoted `shouldSatisfy` T.isInfixOf "abc123"
        other -> expectationFailure ("expected one verdict, got " <> show (length other))

    it "demotes a verdict the refute pass never looked at" $
      case recheckedVerdicts (applyRecheck [criterion] (assessment {assessmentVerdicts = [verdict Nothing]}) (Map.fromList [("abc123", claim)]) []) of
        [demoted] -> do
          verdictVerdict demoted `shouldBe` CannotVerify
          verdictReason demoted `shouldBe` notRefuted
        other -> expectationFailure ("expected one verdict, got " <> show (length other))
