-- | What the route and the start read of an issue before they decide: the
-- bot's own comment and the state it holds, wherever GitHub lists it, who
-- posted a report, and the Fund's lists.
module Dfreview.Trigger.FactsSpec (spec) where

import Data.Aeson (Value (..), toJSON)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..))
import Data.Time.Calendar (fromGregorian)
import Dfreview.Config (Root (..))
import Dfreview.Environment (inActions)
import Dfreview.GitHub (Comment (..))
import Dfreview.StandIn (Call (..), answering, issueAnswers, issueComment, milestoneIssue, stateComment, withReviewers)
import Dfreview.Trigger.Facts (FactOptions (..), Facts (..), Who (..), chargedToday, readFacts, readFactsWithLists)
import Dfreview.Types.People (FundLists (..), ListsSource (..), People (..), noTagging)
import Dfreview.Types.Run (Mode (..), Trigger (..))
import Dfreview.Types.State (BotState (..), RunEntry (..), emptyState)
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
longIssue :: Call -> (Int, Value)
longIssue call = case callPath call of
  "/repos/canton-foundation/canton-dev-fund/issues/7/comments?per_page=100&page=2" -> (200, toJSON [stateComment noon 101 state])
  _ -> issueAnswers noon 7 questions call
  where
    state = (emptyState 7){stateRuns = map charged [1, 2, 3]}
    charged run = RunEntry{entryRun = run, entryAt = noon, entryBy = Just "grantee-one", entryVia = ByCommand, entryCharged = True, entryRefunded = False}

-- | Issue 7 with this body by grantee-one, a delivery report by builder-two
-- in a comment, and the bot's comment, whose state links grantee-one to the
-- grant.
reportedBy :: Text -> Call -> (Int, Value)
reportedBy body call = case callPath call of
  "/repos/canton-foundation/canton-dev-fund/issues/7" -> (200, milestoneIssue noon 7 body)
  _ -> issueAnswers noon 7 [issueComment noon 7 1 "builder-two" report, stateComment noon 2 linked] call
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
fund :: Int -> Call -> (Int, Value)
fund grantees call = case callPath call of
  "/canton-foundation/canton-dev-fund/HEAD/.github/dev-fund-reviewer/grantees.yml" -> (grantees, Null)
  _ -> withReviewers ["reviewer-one"] (issueAnswers noon 7 []) call

spec :: Spec
spec = do
  describe "readFactsWithLists" $ do
    it "finds the bot's comment after the first hundred comments, and the runs of the day its state holds" $ do
      (gh, _) <- answering longIssue
      facts <- readFactsWithLists gh options noLists
      commentId <$> factsBotComment facts `shouldBe` Just 101
      chargedToday (factsWho facts) `shouldBe` 3

    it "counts an outside account's comment as a posted report, but not while the grantee's issue body is the report" $ do
      let posted body = do
            (gh, _) <- answering (reportedBy body)
            (`whoPostedReport` "builder-two") . factsWho <$> readFactsWithLists gh options noLists
      posted "" `shouldReturn` True
      posted report `shouldReturn` False

  describe "readFacts" $
    it "reads the lists the Fund has, goes on without one it has not added, and stops at one GitHub does not give" $ do
      (found, _) <- answering (fund 404)
      factsReviewers <$> inActions (readFacts (Root ".") found options) `shouldReturn` ["reviewer-one"]
      (failing, _) <- answering (fund 500)
      inActions (readFacts (Root ".") failing options) `shouldThrow` isUserError
