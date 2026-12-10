-- | Single signals and conditions of the evidence checklist, on small
-- facts. These cover defects found in review: a condition whose
-- pattern could never match, a signal with a check that read nothing,
-- and two signals that threw away every match.
module Dfreview.Evidence.SignalsSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Dfreview.Evidence.Checklist.Words (Condition (..), Signal (..))
import Dfreview.Evidence.Signals (Answer (..), condition, factsOf, signal)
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
    , contextDelivery = [ReportComment{reportId = 1, reportAuthor = "grantee", reportCreatedAt = posixSecondsToUTCTime 0, reportEditedAt = Nothing, reportUrl = "", reportBody = body}]
    , contextLater = []
    , contextTargets = targets
    }
