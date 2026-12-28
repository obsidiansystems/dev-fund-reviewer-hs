-- | What the route and the start read of an issue before they decide: the
-- bot's own comment and the state it holds, wherever GitHub lists it, who
-- posted a report, the Fund's lists, and the labels of the proposal's pull
-- request.
module Dfreview.Trigger.FactsSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..))
import Data.Time.Calendar (fromGregorian)
import Dfreview.Config (Root (..))
import Dfreview.Environment (inActions)
import Dfreview.GitHub (Comment (..))
import Dfreview.StandIn (Answers, answering, issueAnswers, issueComment, pullAnswers, stateComment, unreadable, withList, withReviewers)
import Dfreview.Trigger.Facts (FactOptions (..), Facts (..), Who (..), chargedToday, proposalAreas, readFacts, readFactsWithLists)
import Dfreview.Types.Milestone qualified as M
import Dfreview.Types.People (FundLists (..), ListsSource (..), People (..), Tagging (..), noTagging)
import Dfreview.Types.Run (Mode (..), Trigger (..))
import Dfreview.Types.State (BotState (..), RunEntry (..), emptyState)
import Dfreview.Types.TestMilestone (milestone, openProposal)
import System.IO.Error (isUserError)
import Test.Hspec

-- | Noon of the day the facts are read.
noon :: UTCTime
noon = UTCTime (fromGregorian 2026 10 28) (12 * 3600)

-- | A read of issue 7 at noon.
options :: FactOptions
options =
  FactOptions
    { factIssue = 7
    , factBotLogin = "dev-fund-reviewer[bot]"
    , factStartLabel = ""
    , factNow = noon
    , factAsOf = Nothing
    , factMode = Review
    , factRunsPerDay = 3
    }

-- | A hundred comments on issue 7, which fill the first page of their list.
questions :: [Value]
questions = [issueComment noon 7 n "reviewer-one" "A question." | n <- [1 .. 100]]

-- | Issue 7 with a hundred comments by reviewer-one and, on the second page,
-- the bot's comment, whose state holds three charged runs of the day.
longIssue :: Answers
longIssue = issueAnswers noon 7 "" (questions <> [stateComment noon 101 state])
  where
    state = (emptyState 7){stateRuns = map charged [1, 2, 3]}
    charged run = RunEntry{entryRun = run, entryAt = noon, entryBy = Just "grantee-one", entryVia = ByCommand, entryCharged = True, entryRefunded = False}

-- | Issue 7 with this body by grantee-one, a delivery report by builder-two
-- in a comment, and the bot's comment, whose state links grantee-one to the
-- grant.
reportedBy :: Text -> Answers
reportedBy body = issueAnswers noon 7 body [issueComment noon 7 1 "builder-two" report, stateComment noon 2 linked]
  where
    linked = (emptyState 7){stateLinked = ["grantee-one"]}

-- | A delivery report, as a comment and as an issue's body.
report :: Text
report = "Delivered: https://github.com/acme/widget and https://acme.example/report." <> T.replicate 20 " Every test passes."

-- | Lists of the Fund that hold nobody.
noLists :: FundLists
noLists = FundLists{listsPeople = People Map.empty, listsTagging = noTagging, listsGrants = [], listsSource = ListsFund}

-- | The Fund's repository with a reviewers.yml that lists reviewer-one, no
-- tagging.yml, a grantees.yml answered with this status, and issue 7
-- without comments.
fund :: Int -> Answers
fund grantees = withList "grantees" (grantees, Null) (withReviewers ["reviewer-one"] (issueAnswers noon 7 "" []))

spec :: Spec
spec = do
  describe "readFactsWithLists" $ do
    it "finds the bot's comment after the first hundred comments, and the runs of the day its state holds" $ do
      (gh, _) <- answering longIssue
      facts <- readFactsWithLists gh options noLists
      commentId <$> factsBotComment facts `shouldBe` Just 101
      chargedToday (factsWho facts) `shouldBe` 3

    it "reads no state for a measurement, so that no run of the day counts" $ do
      (gh, _) <- answering longIssue
      chargedToday . factsWho <$> readFactsWithLists gh options{factMode = Measure} noLists `shouldReturn` 0

    it "counts an outside account's comment as a posted report, but not while the grantee's issue body is the report" $ do
      let posted body = do
            (gh, _) <- answering (reportedBy body)
            (`whoPostedReport` "builder-two") . factsWho <$> readFactsWithLists gh options noLists
      posted "" `shouldReturn` True
      posted report `shouldReturn` False

  describe "readFacts" $ do
    it "reads the lists the Fund has, goes on without one it has not added, and stops at one GitHub does not give" $ do
      (found, _) <- answering (fund 404)
      factsReviewers <$> inActions (readFacts (Root ".") found options) `shouldReturn` ["reviewer-one"]
      (failing, _) <- answering (fund 500)
      inActions (readFacts (Root ".") failing options) `shouldThrow` isUserError

    it "stops as well when GitHub does not give reviewers.yml or tagging.yml" $
      forM_ ["reviewers", "tagging"] $ \list -> do
        (gh, _) <- answering (withList list (500, Null) (fund 404))
        inActions (readFacts (Root ".") gh options) `shouldThrow` isUserError

  describe "proposalAreas" $ do
    it "gives the labels of the proposal PR that are areas of the tagging list, in any letter case" $ do
      (gh, _) <- answering (pullAnswers 12 ["Tooling", "draft"] [])
      proposalAreas gh milestone{M.specProposal = Just openProposal} noTagging{taggingAreas = Map.fromList [("tooling", ["reviewer-one"])]}
        `shouldReturn` ["Tooling"]

    it "gives no area when the labels of the proposal PR cannot be read" $ do
      gh <- unreadable
      proposalAreas gh milestone{M.specProposal = Just openProposal} noTagging `shouldReturn` []
