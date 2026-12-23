-- | Single signals and conditions of the evidence checklist, on small
-- facts. These cover defects found in review: a condition whose
-- pattern could never match, a signal with a check that read nothing,
-- two signals that threw away every match, versions and build steps
-- given in forms or places the signals did not read, and a link to a
-- branch read as missing evidence.
module Dfreview.Evidence.SignalsSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Dfreview.Config.Rules (check)
import Dfreview.Evidence.Checklist.Words (Condition (..), Signal (..))
import Dfreview.Evidence.Signals (Answer (..), Facts (..), condition, factsOf, signal)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Milestone
  ( Context (..)
  , Criterion (..)
  , CriterionKind (..)
  , IssueRef (..)
  , IssueState (..)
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
        `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."

    it "names every repository whose commit was guessed in one sentence" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk and https://github.com/acme/cli" [guessed, guessed{targetRepo = "acme/cli"}]) [])
        `shouldBe` No "The report names no tag or full commit that acme/sdk and acme/cli had by the time of the report."

    it "gives the words of the failed MS-REF check of a repository that does not have the tag the report cites, also one linked at a branch" $ do
      let absentTag = check mempty "MS-REF" Fail "acme/cli" "The delivery report names tag v1.0.0, which acme/cli does not have."
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk and https://github.com/acme/cli" [guessed, guessed{targetRepo = "acme/cli"}]) [absentTag])
        `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report. The delivery report names tag v1.0.0, which acme/cli does not have."
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/cli/tree/main" [guessed{targetRepo = "acme/cli"}]) [absentTag])
        `shouldBe` No "The delivery report names tag v1.0.0, which acme/cli does not have."

    it "gives the words of a failed MS-REF check alone when no other repository was guessed, and never those of a check that did not fail" $ do
      let answer status = signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk" [guessed]) [check mempty "MS-REF" status "acme/sdk" "The delivery report names tag v1.0.0, which acme/sdk does not have."])
      answer Fail `shouldBe` No "The delivery report names tag v1.0.0, which acme/sdk does not have."
      answer Unverified `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."

    it "leaves out the failed MS-REF check of a repository a later comment gives a version for" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk and https://github.com/acme/cli" [guessed, guessed{targetRepo = "acme/cli"}]){contextLater = [commentOf 2 "acme/sdk is delivered as v1.2.0."]} [check mempty "MS-REF" Fail "acme/sdk" "The delivery report names tag v1.0.0, which acme/sdk does not have."])
        `shouldBe` No "The report names no tag or full commit that acme/cli had by the time of the report."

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
        `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/blob/0123456789abcdef0123456789abcdef01234567/src/Lib.daml" [guessed]) [])
        `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."

    it "misses only the repositories that are not linked at a branch" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/main and https://github.com/acme/cli" [guessed, guessed{targetRepo = "acme/cli"}]) [])
        `shouldBe` No "The report names no tag or full commit that acme/cli had by the time of the report."

    it "misses a guessed repository linked at a commit hash as short as seven hex digits, but not at six" $ do
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/abc1234" [guessed]) [])
        `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."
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

    it "neither credits nor misses a repository linked at a version and also at a branch" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/v1.2.0 and https://github.com/acme/sdk/tree/main" [guessed]) [])
        `shouldBe` CannotTell

    it "misses a guessed repository whose address at a branch stands inside a link to another site" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://example.com/?to=https://github.com/acme/sdk/tree/main" [guessed]) [])
        `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."

    it "neither credits nor misses a repository that a later comment of the grantee links at a branch" $
      signal SignalNamedVersion (factsOf ((reviewOf [] "Work is in https://github.com/acme/sdk" [guessed]){contextLater = [ReportComment{reportId = 2, reportAuthor = "grantee", reportCreatedAt = posixSecondsToUTCTime 0, reportEditedAt = Nothing, reportUrl = "", reportBody = "It is on https://github.com/acme/sdk/tree/dev"}]}) [])
        `shouldBe` CannotTell

    it "credits a later comment's link to a release of the repository, not of another one" $ do
      afterLater "Delivered: https://github.com/acme/sdk/releases/tag/v1.2.0" `shouldSatisfy` isYes
      afterLater "Delivered: https://github.com/acme/sdk-cli/releases/tag/v1.2.0" `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."

    it "credits a version that ends a sentence of a later comment, not one given for a longer name" $ do
      afterLater "acme/sdk is delivered as v1.2.0." `shouldSatisfy` isYes
      afterLater "Tagged v1.2.0, clone https://github.com/acme/sdk.git" `shouldSatisfy` isYes
      afterLater "acme/sdk-cli is delivered as v1.2.0." `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."

    it "credits a pull request written as owner/name#N on a line that speaks of a merge, into the repository or with no repository resolved" $ do
      signal SignalNamedVersion (factsOf (reviewOf [] "The SDK is merged in acme/sdk#12." [guessed]) []) `shouldSatisfy` isYes
      signal SignalNamedVersion (factsOf (reviewOf [] "The fix is merged in acme/sdk#12." []) []) `shouldSatisfy` isYes
      signal SignalNamedVersion (factsOf (reviewOf [] "See acme/sdk#3 for the design discussion." [guessed]) []) `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."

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

  describe "the signal that the promised package versions were published by the day of the report" $
    it "names the promised version that was not published, beside a claimed one that was" $
      signal SignalPackagePublished (factsOf (reviewOf [] "" []) [check mempty "MS-VERSION" Pass "npm @acme/sdk@0.9.0" "@acme/sdk 0.9.0 was published 2026-07-20, by the day of the delivery report.", check mempty "MS-VERSION" Fail "promised npm @acme/sdk 1.0" "The milestone promises npm @acme/sdk 1.0, but no such version has been published."])
        `shouldBe` No "The milestone promises npm @acme/sdk 1.0, but no such version has been published."

  describe "the signal that the docs agree with the code" $
    it "gives the failed MS-NAMES check as the reason, not a passing one before it" $
      signal SignalDocsMatch (factsOf (reviewOf [] "" []) [check Map.empty "MS-NAMES" Pass "acme/sdk" "The README's settings are read by the code: LEDGER_URL in src/config.rs.", check Map.empty "MS-NAMES" Fail "acme/cli" "The README tells users to set LEDGER_TOKEN, which the delivered code does not name."])
        `shouldBe` No "The README tells users to set LEDGER_TOKEN, which the delivered code does not name."

  describe "the signals that the files the report names are delivered and the versions it names are published" $
    it "give the failed check as the reason, not a passing one before it" $
      [signal which (factsOf (reviewOf [] "" []) [check Map.empty rule Pass "acme/sdk" "It is there.", check Map.empty rule Fail "acme/cli" "It is not there."]) | (which, rule) <- [(SignalNamedFiles, "MS-FILES"), (SignalPackagePublished, "MS-VERSION")]]
        `shouldBe` [No "It is not there.", No "It is not there."]

  describe "the signal that the report says where the tests run or what they cover" $
    it "finds a test file the report names by its path, also one under __tests__ or named test_*.py, and not a file with only a part of the word in its path" $
      [signal SignalTestsExplained (factsOf (reviewOf [] ("See `" <> path <> "`.") []) []) | path <- ["src/__tests__/env.ts", "src/test_ledger.py", "src/latest/env.ts"]]
        `shouldBe` [Yes "test files by name", Yes "test files by name", No "The report does not say what the tests cover or where they run."]
  where
    isYes = \case
      Yes _ -> True
      _ -> False
    -- the answer for a guessed acme/sdk, after a later comment that says this
    afterLater body = signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk" [guessed]){contextLater = [commentOf 2 body]} [])
    steps body = signal SignalTestSteps (factsOf (reviewOf [] body []) [])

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
    , contextTargets = targets
    }

-- | A comment of the grantee's, with its id and text.
commentOf :: Int -> Text -> ReportComment
commentOf ident body = ReportComment{reportId = ident, reportAuthor = "grantee", reportCreatedAt = posixSecondsToUTCTime 0, reportEditedAt = Nothing, reportUrl = "", reportBody = body}
