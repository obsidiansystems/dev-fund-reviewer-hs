-- | The verdict rules a consumer notices: what a Met may rest on, what a
-- Can't verify needs, what a Partly met may not blame on the review, and
-- that nothing is Not met when no delivery report was read.
module Dfreview.Verify.VerdictsSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Dfreview.Agent.Canned (facts)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Claim (ClaimInput (..), Reason (..), SpecDoc (..), Standing (..), Trust (..), VerifiedClaim (..))
import Dfreview.Types.Milestone (Context (..), Criterion (..), CriterionKind (..), ReportComment (..))
import Dfreview.Types.Sandbox (Network (..), RunRecord (..))
import Dfreview.Types.Verdict (ItemVerdict (..), Verdict (..))
import Dfreview.Verify.Sources (Facts (..))
import Dfreview.Verify.Verdicts (checkSentence, checkVerdict)
import Test.Hspec

spec :: Spec
spec = do
  describe "checkVerdict" $ do
    it "refuses a criterion it does not know" $
      checkVerdict criteria known claims ((item Met [claimId observedClaim]){verdictItem = "D9"}) `shouldSatisfy` refused

    it "refuses a verdict that cites no claim" $
      verdict Met [] `shouldBe` Left "a verdict needs at least one claim: cite the claims that show what you say"

    it "refuses a claim id that was not accepted" $
      checkVerdict criteria known claims (item Met [claimId observedClaim, "nope"]) `shouldSatisfy` refused

    it "refuses a Met that rests only on the report" $
      verdict Met [reportClaim] `shouldSatisfy` refused

    it "refuses a Met that cites a failed claim" $
      verdict Met [observedClaim, failedClaim] `shouldSatisfy` refused

    it "refuses a Met that cites a NOT_VERIFIABLE claim" $
      verdict Met [observedClaim, notFoundClaim] `shouldSatisfy` refused

    it "accepts a Met on an Observed claim" $
      verdict Met [observedClaim] `shouldBe` Right ()

    it "refuses Can't verify without a NOT_VERIFIABLE claim" $
      verdict CannotVerify [observedClaim] `shouldSatisfy` refused

    it "accepts Can't verify with a NOT_VERIFIABLE claim" $
      verdict CannotVerify [notFoundClaim] `shouldBe` Right ()

    it "refuses a Not met that rests only on a NOT_VERIFIABLE claim" $
      verdict NotMet [notFoundClaim] `shouldSatisfy` refused

    it "refuses a Partly met that rests only on a NOT_VERIFIABLE claim" $
      verdict Partly [notFoundClaim] `shouldSatisfy` refused

    it "accepts a Not met that also cites a claim with a location" $
      verdict NotMet [notFoundClaim, observedClaim] `shouldBe` Right ()

    it "accepts a Partly met that also cites a claim with a location" $
      verdict Partly [notFoundClaim, observedClaim] `shouldBe` Right ()

    it "refuses a Not met when the review read no delivery report, and takes the other verdicts then" $ do
      let unreported kind cited = checkVerdict criteria facts claims (item kind (map claimId cited))
      unreported NotMet [observedClaim]
        `shouldBe` Left "Not met needs a delivery report, and the review read none: give the item Can't verify, and say in its reason that no report was read"
      [unreported kind cited | (kind, cited) <- [(Met, [observedClaim]), (Partly, [observedClaim]), (CannotVerify, [notFoundClaim])]] `shouldBe` replicate 3 (Right ())

    it "refuses a Partly met that cites a reason the review could not run" $
      verdict Partly [runLimitClaim, observedClaim] `shouldSatisfy` refused

    it "refuses a Not met that cites a reason the review could not run" $
      verdict NotMet [runLimitClaim, observedClaim] `shouldSatisfy` refused

    it "refuses a Partly met that cites LOCALNET_FAILED" $
      verdict Partly [localnetClaim, statedRunClaim] `shouldSatisfy` refused

    it "refuses a Partly met that cites LOCALNET_LACKS" $
      verdict Partly [localnetLacksClaim, observedClaim] `shouldSatisfy` refused

    it "refuses a Not met or a Partly met that cites a run that could show nothing" $
      [verdict kind [observedClaim, statedRunClaim] | kind <- [NotMet, Partly]]
        `shouldBe` replicate 2 (Left "what the review could not run is the review's own limit, not a shortfall of the delivery: give the item Can't verify with that reason")

    it "refuses a Met that cites a run that could show nothing" $
      verdict Met [observedClaim, statedRunClaim]
        `shouldBe` Left "Met cannot cite a claim code could not verify: a fact it cannot confirm carries no verdict"

    it "refuses a heads-up that cites a run that could show nothing" $
      verdict HeadsUp [observedClaim, statedRunClaim]
        `shouldBe` Left "a heads-up cites no claim code could not verify: what it could not check is Can't verify"

    it "accepts Can't verify with a run that could show nothing only beside a NOT_VERIFIABLE claim" $ do
      verdict CannotVerify [statedRunClaim, runLimitClaim] `shouldBe` Right ()
      verdict CannotVerify [statedRunClaim] `shouldBe` Left "Can't verify needs a NOT_VERIFIABLE claim saying why"

    it "accepts a Not met on a run that failed, and on one that passed but is only Stated" $
      [verdict NotMet [ran] | ran <- [failedRunClaim, passedRunClaim]] `shouldBe` [Right (), Right ()]

    it "needs the report line for USAGE_OR_AFFILIATION" $
      verdict CannotVerify [usageClaim] `shouldSatisfy` refused

    it "accepts USAGE_OR_AFFILIATION with the report line" $
      verdict CannotVerify [usageClaim, reportClaim] `shouldBe` Right ()

    it "needs the failed run for LOCALNET_FAILED" $
      verdict CannotVerify [localnetClaim] `shouldSatisfy` refused

    it "refuses LOCALNET_FAILED with a run that is Observed" $
      verdict CannotVerify [localnetClaim, observedRunClaim] `shouldSatisfy` refused

    it "accepts LOCALNET_FAILED with a run on LocalNet that failed, and with one that could show nothing" $
      [verdict CannotVerify [localnetClaim, ran] | ran <- [failedRunClaim, statedRunClaim]] `shouldBe` [Right (), Right ()]

    it "refuses LOCALNET_FAILED with a run on LocalNet that passed, and with a run that failed with no network" $
      [verdict CannotVerify [localnetClaim, ran] | ran <- [passedRunClaim, offlineRunClaim]]
        `shouldBe` replicate 2 (Left "LOCALNET_FAILED needs the RUN_RESULT claim of the run that tried the step on LocalNet and did not pass")

    it "refuses a heads-up without what was checked, and names the field checked" $
      headsUp [reportClaim] Nothing
        `shouldBe` Left "a heads-up says what the review looked at: give checked"

    it "refuses a heads-up that only repeats the task text" $
      headsUp [specClaim] (Just "the proposal was read") `shouldSatisfy` refused

    it "refuses a heads-up that cites a claim code could not verify" $
      headsUp [reportClaim, notFoundClaim] (Just "the report was read") `shouldSatisfy` refused

    it "refuses a heads-up with a link in what was checked" $
      headsUp [reportClaim] (Just "the report at https://example.org was read") `shouldSatisfy` refused

    it "accepts a heads-up with a fact and what was checked" $
      headsUp [reportClaim] (Just "the report was read") `shouldBe` Right ()

    it "accepts a heads-up that cites the task text beside a fact" $
      headsUp [specClaim, reportClaim] (Just "the report was read") `shouldBe` Right ()

    it "refuses a reason with a link" $
      verdictWith Met [observedClaim] "the file is at https://example.org" `shouldSatisfy` refused

  describe "checkSentence is exported from the verdicts" $
    it "refuses a quality word" $
      checkSentence "a robust result" `shouldSatisfy` isLeft
  where
    isLeft (Left _) = True
    isLeft (Right ()) = False

refused :: Either Text () -> Bool
refused = \case
  Left _ -> True
  Right () -> False

criteria :: [Criterion]
criteria = [Criterion{criterionId = "D1", criterionKind = Deliverable, criterionText = "The widget works.", criterionRaw = Nothing, criterionLine = 1}]

verdict :: Verdict -> [VerifiedClaim] -> Either Text ()
verdict kind cited = checkVerdict criteria known claims (item kind (map claimId cited))

verdictWith :: Verdict -> [VerifiedClaim] -> Text -> Either Text ()
verdictWith kind cited reason = checkVerdict criteria known claims ((item kind (map claimId cited)){verdictReason = reason})

-- | A heads-up that cites these claims and says this of what was checked.
headsUp :: [VerifiedClaim] -> Maybe Text -> Either Text ()
headsUp cited checked = checkVerdict criteria known claims ((item HeadsUp (map claimId cited)){verdictChecked = checked})

item :: Verdict -> [Text] -> ItemVerdict
item kind ids =
  ItemVerdict
    { verdictItem = "D1"
    , verdictVerdict = kind
    , verdictReason = "the source says what it says"
    , verdictChecked = Just "the source was read"
    , verdictClaims = ids
    , verdictRefutation = Nothing
    }

claims :: Map.Map Text VerifiedClaim
claims =
  Map.fromList
    [ (claimId c, c)
    | c <-
        [ observedClaim
        , reportClaim
        , failedClaim
        , notFoundClaim
        , runLimitClaim
        , usageClaim
        , localnetClaim
        , statedRunClaim
        , passedRunClaim
        , failedRunClaim
        , offlineRunClaim
        , specClaim
        , observedRunClaim
        , localnetLacksClaim
        ]
    ]

-- | What the review knew: a delivery report and the runs below.
known :: Facts
known = facts{factsContext = (factsContext facts){contextDelivery = [report]}, factsRuns = runs}
  where
    report = ReportComment{reportId = 0, reportAuthor = "acme", reportCreatedAt = posixSecondsToUTCTime 0, reportEditedAt = Nothing, reportUrl = "", reportBody = "The widget is delivered."}

-- | The runs of the review: one it had to stop, one that passed, one that
-- failed, and one that failed with no network.
runs :: [RunRecord]
runs = [run "a1" Unverified Localnet, run "a2" Pass Localnet, run "a3" Fail Localnet, run "a4" Fail Offline]

-- | A run that ended with this status on this network.
run :: Text -> Status -> Network -> RunRecord
run ident status network = RunRecord{recordId = ident, recordRepo = "acme/widget", recordSha = "a1b2c3", recordCommand = "cargo test", recordStatus = status, recordDetail = "how it ended", recordExit = Nothing, recordTimedOut = False, recordNetwork = network, recordTests = Nothing, recordLog = Nothing}

claim :: Text -> ClaimInput -> Trust -> Standing -> VerifiedClaim
claim ident input trust standing =
  VerifiedClaim
    { claimId = ident
    , claimInput = input
    , claimTrust = trust
    , claimStanding = standing
    , claimSummary = "read"
    , claimQuote = Nothing
    , claimSources = []
    }

observedClaim, reportClaim, failedClaim, notFoundClaim, runLimitClaim, usageClaim, localnetClaim, statedRunClaim, passedRunClaim, failedRunClaim, offlineRunClaim, specClaim, observedRunClaim, localnetLacksClaim :: VerifiedClaim
observedClaim = claim "c1" (TextAtRef "acme/widget" "src/main.rs" 1 2) Harness Observed
reportClaim = claim "c2" (ReportText 0 1 1) Grantee Stated
failedClaim = claim "c3" (CodeCheck "f1") Independent Failed
notFoundClaim = claim "c4" (NotVerifiable NotFoundAfterSearch ["s1"]) Independent Unverifiable
runLimitClaim = claim "c5" (NotVerifiable RunNotAvailable []) Independent Unverifiable
usageClaim = claim "c6" (NotVerifiable UsageOrAffiliation []) Independent Unverifiable
localnetClaim = claim "c7" (NotVerifiable LocalnetFailed []) Independent Unverifiable
statedRunClaim = claim "c8" (RunResult "a1") Harness Stated
passedRunClaim = claim "r2" (RunResult "a2") Harness Stated
failedRunClaim = claim "r3" (RunResult "a3") Harness Failed
offlineRunClaim = claim "r4" (RunResult "a4") Harness Failed
specClaim = claim "c9" (SpecText IssueBody 1 1) Independent Stated
observedRunClaim = claim "c10" (RunResult "a2") Harness Observed
localnetLacksClaim = claim "c11" (NotVerifiable LocalnetLacks []) Independent Unverifiable
