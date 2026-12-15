-- | The second read: which cited claims it drops, which verdicts stand on
-- the claims that survived it, and what a verdict that lost one says
-- instead.
module Dfreview.Post.RecheckSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (ThirdParties (..))
import Dfreview.Post.Recheck
import Dfreview.Types.Claim (ClaimInput (..), Standing (..), Trust (..), VerifiedClaim (..), claimIdOf)
import Dfreview.Types.Milestone (Context (..), Criterion (..), CriterionKind (..), IssueRef (..), IssueState (..), SpecSource (..))
import Dfreview.Types.Milestone qualified as Milestone
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Refutation (..), Verdict (..))
import Dfreview.Verify.Sources (Facts (..), Sources (..))
import Test.Hspec

criterion :: Criterion
criterion = Criterion{criterionId = "A1", criterionKind = Acceptance, criterionText = "The tool runs.", criterionLine = 1}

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
assessment = Assessment{assessmentVerdicts = [verdict (Just Confirmed)], assessmentClaims = [claim], assessmentModel = "test-model", assessmentStopped = Nothing}

recheckWith :: [VerifiedClaim] -> [Dropped] -> [ItemVerdict]
recheckWith passed dropped =
  recheckedVerdicts $
    applyRecheck [criterion] (assessment{assessmentVerdicts = [verdict (Just Confirmed)]}) (Map.fromList [(claimId c, c) | c <- passed]) dropped

-- | The Scan fact the model pass recorded, with the count it read then.
scanClaim :: Text -> VerifiedClaim
scanClaim count =
  VerifiedClaim
    { claimId = claimIdOf input
    , claimInput = input
    , claimTrust = Independent
    , claimStanding = Observed
    , claimSummary = "Scan GET /v1/contracts/abc: /count is " <> count
    , claimQuote = Just count
    , claimSources = ["Scan GET /v1/contracts/abc"]
    }
  where
    input = ScanFact "/v1/contracts/abc" "/count"

-- | An assessment whose one confirmed Met cites this claim.
citing :: VerifiedClaim -> Assessment
citing cited = assessment{assessmentVerdicts = [(verdict (Just Confirmed)){verdictClaims = [claimId cited]}], assessmentClaims = [cited]}

-- | Sources that read nothing but Scan, whose answer to every path holds
-- this count.
scanSources :: Int -> Sources
scanSources count =
  Sources
    { sourceFiles = const Nothing
    , sourceFile = \_ _ -> pure Nothing
    , sourceSearch = \_ _ -> pure []
    , sourcePage = \_ -> pure (Left "not read")
    , sourceVersions = \_ _ -> pure (Right [])
    , sourceReleases = \_ -> pure (Right [])
    , sourceScan = \_ -> pure (Right (object ["count" .= count]))
    , sourceLog = \_ -> pure Nothing
    }

-- | What the review knew. A Scan fact reads none of it.
facts :: Facts
facts =
  Facts
    { factsContext =
        Context
          { contextIssue = IssueRef{issueRefNumber = 7, issueRefTitle = "Milestone 2", issueRefUrl = "https://example.test/issues/7", issueRefState = Open, issueRefBody = ""}
          , contextSpec = Milestone.Spec{specSource = FromProposal, specMilestone = Nothing, specCriteria = [], specNotJudged = [], specProposal = Nothing, specChampionLine = Nothing, specOrganization = Nothing, specNotes = []}
          , contextDelivery = []
          , contextLater = []
          , contextTargets = []
          }
    , factsChecks = []
    , factsRuns = []
    , factsThirdParties = ThirdParties{thirdPartyOwners = [], thirdPartyHosts = []}
    }

-- | The ids of the claims the second read drops, on these sources.
droppedIds :: Sources -> Assessment -> IO [Text]
droppedIds sources cited = map droppedId . recheckedDropped <$> recheck sources facts [criterion] cited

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
      case recheckedVerdicts (applyRecheck [criterion] (assessment{assessmentVerdicts = [verdict Nothing]}) (Map.fromList [("abc123", claim)]) []) of
        [demoted] -> do
          verdictVerdict demoted `shouldBe` CannotVerify
          verdictReason demoted `shouldBe` notRefuted
        other -> expectationFailure ("expected one verdict, got " <> show (length other))

  describe "recheck" $ do
    it "drops a Scan fact whose value changed after the model pass" $
      droppedIds (scanSources 4) (citing (scanClaim "3")) `shouldReturn` [claimId (scanClaim "3")]

    it "keeps a Scan fact whose value is the same" $
      droppedIds (scanSources 3) (citing (scanClaim "3")) `shouldReturn` []
