-- | Single signals and conditions of the evidence checklist, on small
-- facts. These cover defects found in review: a condition whose
-- pattern could never match, a signal with a check that read nothing,
-- two signals that threw away every match, versions and build steps
-- given in forms or places the signals did not read, and a link to a
-- branch read as missing evidence.
module Dfreview.Evidence.SignalsSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Dfreview.Evidence.Checklist.Words (Condition (..), Signal (..))
import Dfreview.Evidence.Signals (Answer (..), Facts (..), condition, factsOf, signal)
import Dfreview.Types.Milestone
  ( Context (..)
  , Criterion (..)
  , CriterionKind (..)
  , IssueRef (..)
  , IssueState (..)
  , OtherComment (..)
  , ReportComment (..)
  , SpecSource (..)
  , Target (..)
  )
import Dfreview.Types.Milestone qualified as M
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Evidence.Signals" $ do
  describe "the condition that a criterion names what a program prints" $ do
    it "holds when a criterion names an output field" $
      condition CondCriteriaNameOutputs (factsOf (reviewOf ["The CLI prints the `balance` and `owner` fields."] "" []) [])
        `shouldBe` True

    it "does not hold for a criterion about something else" $
      condition CondCriteriaNameOutputs (factsOf (reviewOf ["Deliver a Daml library with tests."] "" []) []) `shouldBe` False

  describe "the signal that each delivered repository has a fixed version" $ do
    it "misses a repository whose commit was guessed" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk" [guessed]) [])
        `shouldBe` No "No fixed version is named for acme/sdk."

    it "credits a full commit hash in the same paragraph as the repository" $
      signal SignalNamedVersion (factsOf (reviewOf [] "acme/sdk is delivered at 0123456789abcdef0123456789abcdef01234567." [guessed]) [])
        `shouldSatisfy` isYes

    it "neither credits nor misses a repository linked at a branch, which is no fixed version" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/blob/main/src/Lib.daml" [guessed]) [])
        `shouldBe` CannotTell

    it "credits a repository whose version is fixed, even when the report also links it at a branch" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/main" [guessed{targetGuessed = False}]) [])
        `shouldBe` Yes "acme/sdk at the delivered versions"

    it "misses a guessed repository linked at a tag or a full commit, which is no branch" $ do
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/v1.2.0" [guessed]) [])
        `shouldBe` No "No fixed version is named for acme/sdk."
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/blob/0123456789abcdef0123456789abcdef01234567/src/Lib.daml" [guessed]) [])
        `shouldBe` No "No fixed version is named for acme/sdk."

    it "misses only the repositories that are not linked at a branch" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/main and https://github.com/acme/cli" [guessed, guessed{targetRepo = "acme/cli"}]) [])
        `shouldBe` No "No fixed version is named for acme/cli."

    it "misses a guessed repository linked at a commit hash as short as seven hex digits, but not at six" $ do
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/abc1234" [guessed]) [])
        `shouldBe` No "No fixed version is named for acme/sdk."
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/abc123" [guessed]) [])
        `shouldBe` CannotTell

    it "neither credits nor misses a repository linked at a branch whose name has a slash, or at a tag not named like a version, such as m3" $ do
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/feature/cli" [guessed]) [])
        `shouldBe` CannotTell
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/m3" [guessed]) [])
        `shouldBe` CannotTell

    it "neither credits nor misses a repository whose raw file, blame, commit or commits are linked at a branch" $ do
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/raw/main/acme.dar" [guessed]) [])
        `shouldBe` CannotTell
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/blame/main/src/Lib.daml" [guessed]) [])
        `shouldBe` CannotTell
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/commit/main" [guessed]) [])
        `shouldBe` CannotTell
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/commits/main" [guessed]) [])
        `shouldBe` CannotTell

    it "neither credits nor misses a repository linked at a version by an http or a www address, which the code checks do not try" $ do
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in http://github.com/acme/sdk/tree/v1.2.0" [guessed]) [])
        `shouldBe` CannotTell
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in www.github.com/acme/sdk/tree/v1.2.0" [guessed]) [])
        `shouldBe` CannotTell

    it "neither credits nor misses a repository linked at a branch, whatever the letter case of its name" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/Acme/SDK/tree/main" [guessed]) [])
        `shouldBe` CannotTell

    it "misses a guessed repository whose address at a branch stands inside a link to another site" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://example.com/?to=https://github.com/acme/sdk/tree/main" [guessed]) [])
        `shouldBe` No "No fixed version is named for acme/sdk."

    it "neither credits nor misses a repository that a later comment of the grantee links at a branch" $
      signal SignalNamedVersion (factsOf ((reviewOf [] "Work is in https://github.com/acme/sdk" [guessed]){contextLater = [ReportComment{reportId = 2, reportAuthor = "grantee", reportCreatedAt = posixSecondsToUTCTime 0, reportEditedAt = Nothing, reportUrl = "", reportBody = "It is on https://github.com/acme/sdk/tree/dev"}]}) [])
        `shouldBe` CannotTell

    it "credits a later comment's link to a release of the repository, not of another one" $ do
      afterLater "Delivered: https://github.com/acme/sdk/releases/tag/v1.2.0" `shouldSatisfy` isYes
      afterLater "Delivered: https://github.com/acme/sdk-cli/releases/tag/v1.2.0" `shouldBe` No "No fixed version is named for acme/sdk."

    it "credits a version that ends a sentence of a later comment, not one given for a longer name" $ do
      afterLater "acme/sdk is delivered as v1.2.0." `shouldSatisfy` isYes
      afterLater "Tagged v1.2.0, clone https://github.com/acme/sdk.git" `shouldSatisfy` isYes
      afterLater "acme/sdk-cli is delivered as v1.2.0." `shouldBe` No "No fixed version is named for acme/sdk."

    it "credits a pull request written as owner/name#N on a line that speaks of a merge, into the repository or with no repository resolved" $ do
      signal SignalNamedVersion (factsOf (reviewOf [] "The SDK is merged in acme/sdk#12." [guessed]) []) `shouldSatisfy` isYes
      signal SignalNamedVersion (factsOf (reviewOf [] "The fix is merged in acme/sdk#12." []) []) `shouldSatisfy` isYes
      signal SignalNamedVersion (factsOf (reviewOf [] "See acme/sdk#3 for the design discussion." [guessed]) []) `shouldBe` No "No fixed version is named for acme/sdk."

  describe "the signal that the report gives steps to build and test" $ do
    it "finds a pnpm command run across a workspace" $
      steps "Validation: `pnpm -r build` runs clean." `shouldBe` Yes "a build or test command (pnpm -r build)"

    it "finds the commands of other tools in a code span or a code block" $ do
      [steps ("Run `" <> command <> "`.") | command <- ["make test", "sbt test", "npx hardhat test", "forge test", "./scripts/test.sh", "bash scripts/run.sh", "docker compose -f docker/compose.yml up -d"]]
        `shouldSatisfy` all isYes
      steps "The tests:\n\n```\n$ make test\n```" `shouldSatisfy` isYes

    it "takes no words of a sentence for a command" $
      steps "We make test vectors for each case." `shouldBe` No "No build or test command is given, in the report or the README."

    it "cannot tell when the README of a delivered repository could not be read" $
      signal SignalTestSteps (factsOf (reviewOf [] "The SDK is delivered." [guessed]) []){factsUnreadReadmes = ["acme/sdk"]} `shouldBe` CannotTell

    it "cannot tell when the report links a docs site" $ do
      steps "Guide: https://docs.acme.io/quickstart" `shouldBe` CannotTell
      steps "The docs are published at https://acme.github.io/sdk/" `shouldBe` CannotTell

  describe "the signal that the report states the Daml, Canton and toolchain versions" $ do
    it "finds the Daml SDK and Canton versions a sentence of the report states" $
      signal SignalVersionsStated (factsOf (reviewOf [] "Built with Daml SDK 3.4.9 and tested against Canton 3.5.7." []) [])
        `shouldBe` Yes "versions (Daml SDK 3.4.9 and Canton 3.5.7)"

  describe "the signal that a paragraph on security has something a reader can open" $ do
    it "credits a paragraph on the security review that holds a link" $
      signal SignalSecurityReview (factsOf (reviewOf [] "Security review: https://acme.io/threat-model.pdf; two medium findings fixed." []) [])
        `shouldBe` Yes "a paragraph on security, with a link"

  describe "the condition that the criteria promise a version" $ do
    it "holds for a version named before or after the word for publishing it" $ do
      condition CondCriteriaPromiseVersion (factsOf (reviewOf ["Release v2.0.0 of the SDK on npm."] "" []) [])
        `shouldBe` True
      condition CondCriteriaPromiseVersion (factsOf (reviewOf ["`@acme/sdk` v1.0 published to npm"] "" []) [])
        `shouldBe` True

    it "does not hold for a version of the platform, and holds for the delivery's own beside it" $ do
      condition CondCriteriaPromiseVersion (factsOf (reviewOf ["Publish the SDK to npm with support for Canton 3.4."] "" []) [])
        `shouldBe` False
      condition CondCriteriaPromiseVersion (factsOf (reviewOf ["Release the bindings for Daml SDK 3.4.9, Daml-LF 2.1, Splice 0.5.1 and protocol version 34."] "" []) [])
        `shouldBe` False
      condition CondCriteriaPromiseVersion (factsOf (reviewOf ["Publish v2.0 of the SDK for Canton 3.4."] "" []) [])
        `shouldBe` True

    it "holds for a version of a package whose name ends in the platform's" $
      condition CondCriteriaPromiseVersion (factsOf (reviewOf ["Release acme-daml v1.0 to npm."] "" []) [])
        `shouldBe` True

    it "does not hold for a licence's version or for a package only the report names" $ do
      condition CondCriteriaPromiseVersion (factsOf (reviewOf ["All code is released under the Apache 2.0 licence."] "" []) [])
        `shouldBe` False
      condition CondCriteriaPromiseVersion (factsOf (reviewOf ["Deliver the SDK with tests."] "The crate `acme-core@1.2.3` is on crates.io." []) [])
        `shouldBe` False

  describe "the signal that the report gives the public URL of the deployment" $ do
    it "finds a link its line calls live, whichever words of the criteria made the milestone a deployed one" $
      signal SignalDeploymentUrl (factsOf (reviewOf ["One working example dApp."] "The dApp is live at https://demo.acme.org" []) [])
        `shouldBe` Yes "the deployment at https://demo.acme.org"

    it "takes no video, docs site or code host for the deployment" $
      signal SignalDeploymentUrl (factsOf (reviewOf ["The dApp is deployed."] (T.unlines ["Demo video: https://youtu.be/abc123", "Live docs: https://acme.github.io/sdk", "Deployed code: https://github.com/acme/dapp"]) []) [])
        `shouldBe` No "No public URL of the deployment is given."

    it "takes no local address for the public URL" $
      signal SignalDeploymentUrl (factsOf (reviewOf ["The dApp is deployed."] (T.unlines ["Demo: http://127.0.0.1:3000", "Live demo at http://localhost:3000", "Live on LocalNet: http://wallet.localhost:2000", "Hosted at http://0.0.0.0:8080", "Deployed at [the node](http://[::1]:3000)"]) []) [])
        `shouldBe` No "No public URL of the deployment is given."

    it "asks no URL of a milestone whose criteria put it on LocalNet alone" $
      signal SignalDeploymentUrl (factsOf (reviewOf ["The dashboard is deployed on LocalNet."] "" []) [])
        `shouldBe` CannotTell

    it "finds the deployment a report links where the criteria also name LocalNet" $
      signal SignalDeploymentUrl (factsOf (reviewOf ["Deploy the explorer to DevNet; run its tests on LocalNet."] "Live on DevNet: https://explorer.acme.io" []) [])
        `shouldBe` Yes "the deployment at https://explorer.acme.io"

    it "asks the URL of a milestone deployed to TestNet whose tests run on LocalNet" $
      signal SignalDeploymentUrl (factsOf (reviewOf ["The explorer is deployed to TestNet; its tests run on LocalNet."] "" []) [])
        `shouldBe` No "No public URL of the deployment is given."

    it "asks no URL of an SDK whose criteria name a dApp only in passing, and asks it of one deployed to TestNet" $ do
      signal SignalDeploymentUrl (factsOf (reviewOf ["A Go SDK, aligned upstream with wallet and dApp interoperability."] "" []) [])
        `shouldBe` CannotTell
      signal SignalDeploymentUrl (factsOf (reviewOf ["A Go SDK, with a demo dApp deployed to TestNet."] "" []) [])
        `shouldBe` No "No public URL of the deployment is given."

  describe "the condition that the criteria say the delivery is live" $ do
    it "does not hold for code on a code host or a registry, with an adjective before it or none, and holds for a deployment" $ do
      filter saysLive ["Source code hosted on a public GitHub repository.", "Source code hosted on its own GitHub repository.", "A publicly available npm package.", "The SDK is publicly available as an npm package."]
        `shouldBe` []
      filter (not . saysLive) ["The explorer is deployed to DevNet.", "The explorer is hosted at https://explorer.acme.io.", "The explorer is publicly available.", "The explorer is publicly available on MainNet."]
        `shouldBe` []

    it "does not hold for other teams' use in production" $ do
      condition CondCriteriaSayLive (factsOf (reviewOf ["At least 5 Featured Apps use the SDK in production on MainNet."] "" []) [])
        `shouldBe` False
      condition CondCriteriaSayLive (factsOf (reviewOf ["The indexer runs in production on MainNet."] "" []) [])
        `shouldBe` True

  describe "the condition that the criteria name a network, an end-to-end flow or an on-ledger step for the delivery's own steps" $ do
    it "does not hold for a network named only where other teams use the work" $ do
      condition CondCriteriaNameNetwork (factsOf (reviewOf ["At least 5 Featured Apps use the SDK in production on MainNet."] "" []) [])
        `shouldBe` False
      condition CondCriteriaNameNetwork (factsOf (reviewOf ["At least 5 Featured Apps use the SDK.", "The bridge settles a transfer on DevNet."] "" []) [])
        `shouldBe` True
      condition CondCriteriaNameNetwork (factsOf (reviewOf ["At least 3 Featured Apps in production on MainNet."] "" []) [])
        `shouldBe` False
      condition CondCriteriaNameNetwork (factsOf (reviewOf ["Deploy 2 validators on TestNet running the bridge."] "" []) [])
        `shouldBe` True

    it "holds for end-to-end examples of the delivery's own, and not for those other teams run" $ do
      condition CondCriteriaNameNetwork (factsOf (reviewOf ["Add at least 2 end-to-end reference examples using generated types."] "" []) [])
        `shouldBe` True
      condition CondCriteriaNameNetwork (factsOf (reviewOf ["At least 3 partner teams run the e2e examples."] "" []) [])
        `shouldBe` False

    it "holds for a step on the ledger of the delivery's own, and not for a verb alone" $ do
      condition CondCriteriaNameNetwork (factsOf (reviewOf ["Demonstrate codegen -> submit command -> observe transaction -> query ACS on both gRPC and JSON paths."] "" []) [])
        `shouldBe` True
      condition CondCriteriaNameNetwork (factsOf (reviewOf ["Initial SDK surface for create/query/withdraw/cancel."] "" []) [])
        `shouldBe` False

  describe "the signal that the steps that need a node ran" $ do
    it "takes no CI run whose paragraph says nothing of the node" $
      signal SignalNodeSteps (factsOf (reviewOf [] "Bring up LocalNet, then run `cargo test --test live`.\n\nThe unit tests need no node: https://github.com/acme/streams/actions/runs/90612" []) [])
        `shouldBe` No "The report names the network and a command, but no log, CI run or update IDs show that steps that need a node ran."

    it "takes a pasted run only where its block or the paragraph before it names the node" $ do
      signal SignalNodeSteps (factsOf (reviewOf [] "The live suite against LocalNet:\n\n```\ntest result: ok. 12 passed; 0 failed\n```" []) [])
        `shouldBe` Yes "a log for the steps that need a node"
      signal SignalNodeSteps (factsOf (reviewOf [] "The unit tests:\n\n```\ntest result: ok. 12 passed; 0 failed\n```\n\nBring up LocalNet, then run `cargo test --test live`." []) [])
        `shouldBe` No "The report names the network and a command, but no log, CI run or update IDs show that steps that need a node ran."

    it "ties a table row to the node by its own words, not by another row's" $
      signal SignalNodeSteps (factsOf (reviewOf [] "| Part | Evidence |\n| --- | --- |\n| Validator count | `localnet.yaml` |\n| Smoke test | `cargo test --test smoke`, https://github.com/acme/kit/actions/runs/7 |" []) [])
        `shouldBe` No "No log, CI run or update IDs show that steps that need a node ran."

    it "says the report names the network and a command only where a command stands in a part tied to the node" $ do
      signal SignalNodeSteps (factsOf (reviewOf [] "Featured Apps run the SDK on MainNet.\n\nTo upgrade the bindings, run `cargo test`." []) [])
        `shouldBe` No "No log, CI run or update IDs show that steps that need a node ran."
      signal SignalNodeSteps (factsOf (reviewOf [] "Bring up LocalNet, then run `make e2e`." []) [])
        `shouldBe` No "The report names the network and a command, but no log, CI run or update IDs show that steps that need a node ran."

    it "takes a deployment that a DevNet line links" $
      signal SignalNodeSteps (factsOf (reviewOf [] "Bring up LocalNet, then run `cargo test --test live`.\n\n[streams.acme.org](https://streams.acme.org) - Live on DevNet" []) [])
        `shouldBe` Yes "the deployment on the network"

    it "takes no docs site for proof that the steps ran" $
      signal SignalNodeSteps (factsOf (reviewOf [] "The steps are on the docs site: https://acme.github.io/streams" []) [])
        `shouldBe` No "No network, steps, log or update IDs are given for the steps that need a node."

  describe "the signal that the report names the adopters" $ do
    it "credits adopters in a labelled list, or a linked name that uses the work" $ do
      signal SignalAdopters (factsOf (reviewOf [] "Teams using the SDK: [Acme Pay](https://acme.io), [Beta Wallet](https://beta.example)" []) [])
        `shouldBe` Yes "the adopters, with links"
      signal SignalAdopters (factsOf (reviewOf [] "[Acme Pay](https://acme.io) uses the SDK in production." []) [])
        `shouldBe` Yes "the adopters, with links"

    it "credits a comment another account posted on the issue before the report" $
      signal SignalAdopters (factsOf (reviewOf [] "The SDK is used by seven teams." []){contextOthers = [OtherComment{otherAuthor = "acme-pay", otherUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/1#issuecomment-2"}]} [])
        `shouldBe` Yes "comments on the issue by other accounts"

    it "calls the adopters missing when the report links none and no other account commented before it" $
      signal SignalAdopters (factsOf (reviewOf [] "The SDK is used by seven teams." []) [])
        `shouldBe` No "No adopter or evaluator is named with a link, and no other account commented on the issue before the report."

    it "asks the party IDs of the apps or validators the criteria count, and not of the teams they count" $ do
      signal SignalAdopters (factsOf (reviewOf ["At least 5 Featured Apps use the SDK."] "Featured Apps using the SDK: [Acme Pay](https://acme.io), [Beta Wallet](https://beta.example)" []) [])
        `shouldBe` No "The criteria count apps or validators, and no party ID is given for them."
      signal SignalAdopters (factsOf (reviewOf ["At least 5 Featured Apps use the SDK."] ("Featured Apps using the SDK: [Acme Pay](https://acme.io) (" <> partyOf "acme-pay" <> "), [Beta Wallet](https://beta.example) (" <> partyOf "beta-wallet" <> ")") []) [])
        `shouldBe` Yes "party IDs"
      signal SignalAdopters (factsOf (reviewOf ["At least 5 teams use the SDK."] "Teams using the SDK: [Acme Pay](https://acme.io), [Beta Wallet](https://beta.example)" []) [])
        `shouldBe` Yes "the adopters, with links"
      signal SignalAdopters (factsOf (reviewOf ["At least 5 validators use the API."] "Validators using the API: [Acme Node](https://acme.io), [Beta Node](https://beta.example)" []) [])
        `shouldBe` No "The criteria count apps or validators, and no party ID is given for them."
      signal SignalAdopters (factsOf (reviewOf ["The API is used by at least 5 validators."] "Validators using the API: [Acme Node](https://acme.io)" []) [])
        `shouldBe` No "The criteria count apps or validators, and no party ID is given for them."

    it "takes no party ID given for a payout" $
      signal SignalAdopters (factsOf (reviewOf ["At least 5 Featured Apps use the SDK."] "Featured Apps using the SDK: [Acme Pay](https://acme.io), [Beta Wallet](https://beta.example)" []){contextLater = [commentOf 2 ("This is the party for the payout:\n\n" <> partyOf "acme"), commentOf 3 ("From now on the payouts go to " <> partyOf "acme-treasury")]} [])
        `shouldBe` No "The criteria count apps or validators, and no party ID is given for them."

    it "takes no single party ID, given once or twice, whatever words stand beside it" $ do
      signal SignalAdopters (factsOf (reviewOf ["At least 5 Featured Apps use the SDK."] "Featured Apps using the SDK: [Acme Pay](https://acme.io), [Beta Wallet](https://beta.example)" []){contextLater = [commentOf 2 ("Here is the party we would like to use for this: `" <> partyOf "acme" <> "`")]} [])
        `shouldBe` No "The criteria count apps or validators, and no party ID is given for them."
      signal SignalAdopters (factsOf (reviewOf ["At least 5 Featured Apps use the SDK."] "Featured Apps using the SDK: [Acme Pay](https://acme.io), [Beta Wallet](https://beta.example)" []){contextLater = [commentOf 2 ("Here is the party we would like to use for this: `" <> partyOf "acme" <> "`"), commentOf 3 ("You can use the same wallet, " <> partyOf "acme")]} [])
        `shouldBe` No "The criteria count apps or validators, and no party ID is given for them."

    it "names no adopter by a word only listed among other things, on a line with no use verb" $ do
      signal SignalAdopters (factsOf (reviewOf [] "The API serves the network surface (validators, Featured Apps, CC price): https://api.acme.io/openapi.json" []) [])
        `shouldBe` No "No adopter or evaluator is named with a link, and no other account commented on the issue before the report."
      signal SignalAdopters (factsOf (reviewOf [] "The API serves (Featured Apps, CC price): https://api.acme.io/openapi.json" []) [])
        `shouldBe` No "No adopter or evaluator is named with a link, and no other account commented on the issue before the report."
      signal SignalAdopters (factsOf (reviewOf [] "[Acme Pay](https://acme.io), Featured App, runs the SDK in production." []) [])
        `shouldBe` Yes "the adopters, with links"

  describe "the condition that the criteria count adopters" $ do
    it "holds for two nouns joined by a slash, and for adopters that demonstrate, evaluate, try or give feedback" $
      filter (not . countsAdopters) ["At least 7 external projects/teams demonstrate a LocalNet workflow.", "Three teams evaluate the SDK.", "Ten users try the wallet.", "Two partners give feedback on the API."]
        `shouldBe` []
    it "holds for a count in words after used by" $
      countsAdopters "The SDK is used by three teams." `shouldBe` True
    it "does not hold for the delivery's own samples and examples" $
      filter countsAdopters ["Two sample dApps demonstrate the flows.", "Deliver 2 example projects demonstrating the SDK."]
        `shouldBe` []
  where
    isYes = \case
      Yes _ -> True
      _ -> False
    saysLive criterion = condition CondCriteriaSayLive (factsOf (reviewOf [criterion] "" []) [])
    -- the answer for a guessed acme/sdk, after a later comment that says this
    afterLater body = signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk" [guessed]){contextLater = [commentOf 2 body]} [])
    steps body = signal SignalTestSteps (factsOf (reviewOf [] body []) [])
    countsAdopters criterion = condition CondCriteriaCountAdopters (factsOf (reviewOf [criterion] "" []) [])

guessed :: Target
guessed = Target{targetRepo = "acme/sdk", targetSha = "fedcba9876543210fedcba9876543210fedcba98", targetHow = "guessed", targetGuessed = True, targetBeforeReport = False}

-- | A context with the given criteria, report text and targets.
reviewOf :: [Text] -> Text -> [Target] -> Context
reviewOf criteria body targets =
  Context
    { contextIssue = IssueRef{issueRefNumber = 1, issueRefTitle = "Milestone 1", issueRefUrl = "", issueRefState = Open, issueRefBody = ""}
    , contextSpec =
        M.Spec
          { M.specSource = FromProposal
          , M.specMilestone = Just "1"
          , M.specCriteria = [Criterion{criterionId = "A" <> T.pack (show n), criterionKind = Acceptance, criterionText = text, criterionLine = n} | (n, text) <- zip [1 ..] criteria]
          , M.specNotJudged = []
          , M.specProposal = Nothing
          , M.specChampionLines = []
          , M.specOrganization = Nothing
          , M.specNotes = []
          }
    , contextDelivery = [commentOf 1 body]
    , contextLater = []
    , contextOthers = []
    , contextTargets = targets
    }

-- | A comment of the grantee's, with its id and text.
commentOf :: Int -> Text -> ReportComment
commentOf ident body = ReportComment{reportId = ident, reportAuthor = "grantee", reportCreatedAt = posixSecondsToUTCTime 0, reportEditedAt = Nothing, reportUrl = "", reportBody = body}

-- | A party ID with the given name.
partyOf :: Text -> Text
partyOf name = name <> "::1220" <> T.replicate 64 "a"
