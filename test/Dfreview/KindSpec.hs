-- | Which issues the bot reviews: the milestone title forms, and what an
-- amendment is.
module Dfreview.KindSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as T
import Dfreview.GitHub (Issue (..))
import Dfreview.Kind
import Data.Time (UTCTime)
import Data.Time.Format (defaultTimeLocale, parseTimeOrError)
import Test.Hspec

at :: Text -> UTCTime
at = parseTimeOrError True defaultTimeLocale "%FT%T%QZ" . T.unpack

issue :: Text -> Issue
issue title =
  Issue
    { issueNumber = 7
    , issueTitle = title
    , issueBody = ""
    , issueOpen = True
    , issueAuthor = "alice"
    , issueLabels = []
    , issueAssignees = []
    , issueIsPull = False
    , issueCreatedAt = at "2026-10-28T10:00:00Z"
    , issueUpdatedAt = at "2026-10-28T10:00:00Z"
    , issueClosedAt = Nothing
    , issueUrl = "https://example.com/7"
    }

spec :: Spec
spec = do
  describe "Dfreview.Kind" $ do
    it "takes the milestone title forms" $ do
      isMilestoneIssue (issue "M1 - deliver the ledger") `shouldBe` True
      isMilestoneIssue (issue "Adoption Milestone A1") `shouldBe` True
      isMilestoneIssue (issue "Milestone 3b") `shouldBe` True
      isMilestoneIssue (issue "Phase 2 of the rollout") `shouldBe` True

    it "takes an issue the label milestone-tracking marks, title or not" $
      isMilestoneIssue (issue "A milestone in other words") {issueLabels = ["milestone-tracking"]} `shouldBe` True

    it "takes the Mileston typo" $
      isMilestoneIssue (issue "Mileston 2") `shouldBe` True

    it "takes nothing else" $ do
      isMilestoneIssue (issue "A question about the ledger") `shouldBe` False
      isMilestoneIssue (issue "Milestone 3") {issueLabels = ["proposal-tracking"]} `shouldBe` False

    it "takes a pull request for no milestone" $
      isMilestoneIssue (issue "Milestone 3") {issueIsPull = True} `shouldBe` False

    it "takes an amendment for no milestone, however the title looks" $ do
      isMilestoneIssue (issue "Milestone 3") {issueLabels = ["amendment"]} `shouldBe` False
      isMilestoneIssue (issue "Scope amendment of Milestone 3") `shouldBe` False
      isMilestoneIssue (issue "Uplift of Milestone 3") `shouldBe` False

    it "reads an Amends line in the title or the body as an amendment" $ do
      isAmendment (issue "Milestone 3") `shouldBe` False
      isAmendment (issue "Milestone 3") {issueBody = "Amends: #12\n"} `shouldBe` True
      isAmendment (issue "**Amends:** #12") `shouldBe` True
      isAmendment (issue "Milestone 3") {issueBody = "This amends #12 in passing."} `shouldBe` False
