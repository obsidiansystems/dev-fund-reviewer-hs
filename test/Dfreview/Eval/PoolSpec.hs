module Dfreview.Eval.PoolSpec (spec) where

import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Eval.Draw.Plan
import Dfreview.Eval.Draw.Pool
import Dfreview.Eval.Frame
import Dfreview.Eval.Ledger
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Eval.Draw.Pool" $ do
  describe "pool" $ do
    it "takes an issue that passes every rule into its stratum" $ do
      let p = poolOf [issue 1, issue 2 `labelled` LabelSentBack] []
      map frameIssueNumber (poolAccepted p) `shouldBe` [1]
      map frameIssueNumber (poolSentBack p) `shouldBe` [2]
      poolRefused p `shouldBe` []

    it "refuses an issue the ledger names, with its categories" $
      refusals [issue 1] [("repoCited", [1]), ("backtest", [1])]
        `shouldBe` [(1, RefExcluded, Just ["backtest", "repoCited"])]

    it "refuses an issue whose twin was used, naming the twin" $
      refusals [issue 1 `onMilestone` "12/1", issue 2 `onMilestone` "12/1"] [("development", [2])]
        `shouldBe` [(1, RefSameMilestone, Just ["2"]), (2, RefExcluded, Just ["development"])]

    it "does not refuse an issue whose twin is only out of scope" $
      refusals [issue 1 `onMilestone` "12/1", issue 2 `onMilestone` "12/1"] [("outOfScope", [2])]
        `shouldBe` [(2, RefExcluded, Just ["outOfScope"])]

    it "refuses a kind outside the plan" $
      refusals [(issue 1){frameIssueKind = DaMaintenance}] [] `shouldBe` [(1, RefOutOfScope, Just ["da-maintenance"])]

    it "refuses a label in no stratum, or none" $
      refusals [issue 1 `labelled` LabelClosedNotAccepted, (issue 2){frameIssueLabel = Nothing}] []
        `shouldBe` [(1, RefNoStratum, Just ["closed-not-accepted"]), (2, RefNoStratum, Just ["none"])]

    it "refuses a confidence below the plan's" $
      refusals [(issue 1){frameIssueConfidence = Just Medium}, (issue 2){frameIssueConfidence = Nothing}] []
        `shouldBe` [(1, RefLowConfidence, Just ["medium"]), (2, RefLowConfidence, Just ["none"])]

    it "refuses an issue without a delivery comment, or one without an id" $
      refusals [(issue 1){frameIssueDelivery = Nothing}, (issue 2){frameIssueDelivery = Just (delivery 0)}] []
        `shouldBe` [(1, RefNoDelivery, Nothing), (2, RefNoDelivery, Nothing)]

    it "gives an issue that fails several rules only the first" $
      refusals [(issue 1){frameIssueKind = NotAMilestone, frameIssueDelivery = Nothing}] [("playbook", [1])]
        `shouldBe` [(1, RefExcluded, Just ["playbook"])]

    it "refuses an issue when the ledger names another issue of its milestone, and says which one" $ do
      let twins =
            [issue n `onMilestone` key | (n, key) <- [(1, "12/1"), (2, "12/1"), (3, "13/1"), (4, "13/1")]]
              <> [issue n `onMilestone` "14/1" `labelled` LabelSentBack | n <- [5, 6]]
          p = poolOf twins [("backtest", [1, 4])]
      [(refusedNumber r, refusalName (refusedReason r), refusedDetail r) | r <- poolRefused p]
        `shouldBe` [ (1, "excluded", Just ["backtest"])
                   , (2, "same-milestone", Just ["1"])
                   , (3, "same-milestone", Just ["4"])
                   , (4, "excluded", Just ["backtest"])
                   ]
      map frameIssueNumber (poolSentBack p) `shouldBe` [5, 6]

    it "keeps the frame's order" $
      map frameIssueNumber (poolAccepted (poolOf [issue 3, issue 1, issue 2] [])) `shouldBe` [3, 1, 2]

  describe "stratumOf" $
    it "admits a high-confidence label when the plan lowers sent-back to medium" $ do
      let plan = defaultPlan{planMinConfidence = (planMinConfidence defaultPlan){forSentBack = Medium}}
          sentBack = issue 1 `labelled` LabelSentBack
      stratumOf plan sentBack `shouldBe` Just SentBack
      stratumOf plan sentBack{frameIssueConfidence = Just Medium} `shouldBe` Just SentBack
      stratumOf defaultPlan sentBack{frameIssueConfidence = Just Medium} `shouldBe` Nothing

  describe "drawSizes" $ do
    it "counts the eligible issues of a pool" $
      eligibleCounts (poolOf [issue 1, issue 2, issue 3 `labelled` LabelSentBack] []) `shouldBe` Sizes 2 1

    it "takes every sent-back issue up to the cap, and fills the rest with accepted" $ do
      drawSizes defaultPlan (Sizes 30 14) `shouldBe` Right (Sizes 10 10)
      drawSizes defaultPlan (Sizes 30 4) `shouldBe` Right (Sizes 16 4)

    it "draws with exactly the minimum of sent-back issues and exactly enough accepted" $
      drawSizes defaultPlan (Sizes 19 1) `shouldBe` Right (Sizes 19 1)

    it "stops one accepted issue short, and with no sent-back issue" $ do
      drawSizes defaultPlan (Sizes 18 1) `shouldSatisfy` isLeft
      drawSizes defaultPlan (Sizes 30 0) `shouldSatisfy` isLeft

    it "says why it stops" $ do
      either (T.isInfixOf "no catch share") (const False) (drawSizes defaultPlan (Sizes 30 0)) `shouldBe` True
      either (T.isInfixOf "20 are needed") (const False) (drawSizes defaultPlan (Sizes 5 3)) `shouldBe` True

-- | The pool of the given issues under the default plan, with a ledger of
-- the given categories and their issues.
poolOf :: [FrameIssue] -> [(Text, [Int])] -> Pool
poolOf issues categories =
  pool
    defaultPlan
    Frame{frameVersion = 1, frameSnapshot = "test", frameMethod = Nothing, frameIssues = issues}
    Ledger
      { ledgerVersion = 1
      , ledgerUpdated = "test"
      , ledgerMethod = Nothing
      , ledgerNote = Nothing
      , ledgerCategories = Map.fromList [(name, Category "r" Nothing (Just ns) Nothing Nothing Nothing) | (name, ns) <- categories]
      }

refusals :: [FrameIssue] -> [(Text, [Int])] -> [(Int, RefusalReason, Maybe [Text])]
refusals issues categories = [(refusedNumber r, refusedReason r, refusedDetail r) | r <- poolRefused (poolOf issues categories)]

-- | An accepted, high-confidence project issue with a delivery: eligible.
issue :: Int -> FrameIssue
issue n =
  FrameIssue
    { frameIssueNumber = n
    , frameIssueTitle = Nothing
    , frameIssueKind = Project
    , frameIssueClosed = Nothing
    , frameIssueMilestone = Nothing
    , frameIssueLabel = Just LabelAccepted
    , frameIssueConfidence = Just High
    , frameIssueNeverAccepted = Nothing
    , frameIssueDelivery = Just (delivery 100)
    , frameIssueExcluded = Nothing
    }

labelled :: FrameIssue -> FrameLabel -> FrameIssue
labelled i label = i{frameIssueLabel = Just label}

onMilestone :: FrameIssue -> Text -> FrameIssue
onMilestone i key = i{frameIssueMilestone = Just key}

delivery :: Int -> Delivery
delivery ident =
  Delivery
    { deliveryId = ident
    , deliveryAt = read "2026-06-30 13:03:42 UTC"
    , deliveryBy = "someone"
    , deliveryEditedAfterT = Nothing
    , deliveryEditedAfterReply = Nothing
    , deliveryEarlier = Nothing
    , deliveryEarlierByAuthor = Nothing
    }
