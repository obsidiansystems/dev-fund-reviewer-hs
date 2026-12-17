-- | Single signals and conditions of the evidence checklist, on small
-- facts. These cover defects found in review: a condition whose
-- pattern could never match, a signal with a check that read nothing,
-- two signals that threw away every match, and versions and build steps
-- given in forms or places the signals did not read.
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
          , M.specChampionLine = Nothing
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
