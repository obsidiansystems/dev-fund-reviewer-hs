-- | What the route and the start read of an issue before they decide: the
-- bot's own comment and the state it holds, wherever GitHub lists it, and
-- the Fund's lists.
module Dfreview.Trigger.FactsSpec (spec) where

import Data.Aeson (Value (..), toJSON)
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime (..))
import Data.Time.Calendar (fromGregorian)
import Dfreview.Config (Root (..))
import Dfreview.Environment (inActions)
import Dfreview.GitHub (Comment (..))
import Dfreview.StandIn (Call (..), answering, issueAnswers, issueComment, stateComment, withReviewers)
import Dfreview.Trigger.Facts (FactOptions (..), Facts (..), chargedToday, readFacts, readFactsWithLists)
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

-- | The Fund's repository with a reviewers.yml that lists reviewer-one, no
-- tagging.yml, a grantees.yml answered with this status, and issue 7
-- without comments.
fund :: Int -> Call -> (Int, Value)
fund grantees call = case callPath call of
  "/canton-foundation/canton-dev-fund/HEAD/.github/dev-fund-reviewer/grantees.yml" -> (grantees, Null)
  _ -> withReviewers ["reviewer-one"] (issueAnswers noon 7 []) call

spec :: Spec
spec = do
  describe "readFactsWithLists" $
    it "finds the bot's comment after the first hundred comments, and the runs of the day its state holds" $ do
      (gh, _) <- answering longIssue
      facts <- readFactsWithLists gh options FundLists{listsPeople = People Map.empty, listsTagging = noTagging, listsGrants = [], listsSource = ListsFund}
      commentId <$> factsBotComment facts `shouldBe` Just 101
      chargedToday (factsWho facts) `shouldBe` 3

  describe "readFacts" $
    it "reads the lists the Fund has, goes on without one it has not added, and stops at one GitHub does not give" $ do
      (found, _) <- answering (fund 404)
      factsReviewers <$> inActions (readFacts (Root ".") found options) `shouldReturn` ["reviewer-one"]
      (failing, _) <- answering (fund 500)
      inActions (readFacts (Root ".") failing options) `shouldThrow` isUserError
