-- | Tests of the board decision: every way it leaves the Status, and the two
-- transitions that move a milestone on.
module Dfreview.BoardSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Board
import Dfreview.Config (BoardConfig (..), Root (..), loadBoardConfig)
import Dfreview.Types.Writes (BoardOutcome (..))
import Test.Hspec

config :: BoardConfig
config =
  BoardConfig
    { boardOrg = "canton-foundation"
    , boardRepository = "canton-foundation/canton-dev-fund"
    , boardProjectNumber = 5
    , boardProjectTitle = "Dev Fund Milestones"
    , boardField = "Status"
    , boardTargets =
        Map.fromList
          [ ("evidence-incomplete", "Ready for evidence")
          , ("review-posted", "Ready for Milestone Review")
          ]
    , boardMayChangeFrom = [Nothing, Just "In Progress", Just "Ready for evidence", Just "Ready for Milestone Review"]
    , boardForbidden = ["Ready for Vote", "Milestone Approved", "Payment under way", "Done"]
    }

base :: BoardView
base =
  BoardView
    { viewIssueOpen = True
    , viewMilestoneIssue = True
    , viewOnBoard = True
    , viewArchived = False
    , viewCurrentStatus = Just "In Progress"
    , viewStatusChanges = []
    , viewReportChangedAt = Nothing
    }

at :: Int -> UTCTime
at seconds = UTCTime (fromGregorian 2026 1 1) (fromIntegral seconds)

change :: Int -> Bool -> Bool -> StatusChange
change seconds isBot automated =
  StatusChange{statusChangeAt = at seconds, statusChangeBy = Just "someone", statusChangeByBot = isBot, statusChangeAutomated = automated, statusChangeTo = "In Progress"}

spec :: Spec
spec = do
  describe "decideStatus" $ do
    it "sets the column a review-posted run asks for" $
      decideStatus config base (Just ReviewPosted) `shouldBe` SetStatus "Ready for Milestone Review"
    it "sets the column an incomplete-evidence run asks for" $
      decideStatus config base (Just EvidenceIncomplete) `shouldBe` SetStatus "Ready for evidence"
    it "leaves the Status when the run moves no column" $
      decideStatus config base Nothing `shouldBe` Leave NoTarget
    it "leaves a closed issue" $
      decideStatus config base{viewIssueOpen = False} (Just ReviewPosted) `shouldBe` Leave IssueClosed
    it "leaves an issue that is not a milestone" $
      decideStatus config base{viewMilestoneIssue = False} (Just ReviewPosted) `shouldBe` Leave NotMilestoneIssue
    it "leaves an issue that is not on the board, and never adds it" $
      decideStatus config base{viewOnBoard = False, viewCurrentStatus = Nothing} (Just ReviewPosted) `shouldBe` Leave NotOnBoard
    it "leaves an archived item" $
      decideStatus config base{viewArchived = True} (Just ReviewPosted) `shouldBe` Leave ItemArchived
    it "leaves a Status it may never change" $
      decideStatus config base{viewCurrentStatus = Just "Ready for Vote"} (Just ReviewPosted) `shouldBe` Leave StatusForbidden
    it "leaves a Status it may not change from" $
      decideStatus config base{viewCurrentStatus = Just "Blocked"} (Just ReviewPosted) `shouldBe` Leave StatusNotAllowed
    it "leaves a target the config forbids" $
      decideStatus config{boardForbidden = "Ready for Milestone Review" : boardForbidden config} base (Just ReviewPosted)
        `shouldBe` Leave TargetNotAllowed
    it "leaves an item that already has the target" $
      decideStatus config base{viewCurrentStatus = Just "Ready for Milestone Review"} (Just ReviewPosted) `shouldBe` Leave AlreadySet
    it "leaves a person's move while the report is unchanged" $
      decideStatus config base{viewStatusChanges = [change 20 False False, change 10 True False]} (Just ReviewPosted)
        `shouldBe` Leave SetByPerson
    it "leaves a person's move when the report last changed before it or in the same second" $
      map (\seconds -> decideStatus config base{viewStatusChanges = [change 20 False False], viewReportChangedAt = Just (at seconds)} (Just ReviewPosted)) [10, 20]
        `shouldBe` replicate 2 (Leave SetByPerson)
    it "still moves the item when the report changed after the person's move" $
      decideStatus
        config
        base
          { viewStatusChanges = [change 20 False False, change 10 True False]
          , viewReportChangedAt = Just (at 30)
          }
        (Just ReviewPosted)
        `shouldBe` SetStatus "Ready for Milestone Review"
    it "still moves the item when the last change was the board's automation" $
      decideStatus config base{viewStatusChanges = [change 20 False True]} (Just ReviewPosted)
        `shouldBe` SetStatus "Ready for Milestone Review"
    it "still moves the item when the last change was the bot's" $
      decideStatus config base{viewStatusChanges = [change 20 True False, change 10 False False]} (Just ReviewPosted)
        `shouldBe` SetStatus "Ready for Milestone Review"

  describe "config/board.json" $ do
    it "names two distinct targets, none forbidden, and no mayChangeFrom value forbidden" $ do
      board <- loadBoardConfig (Root ".")
      Map.keys (boardTargets board) `shouldMatchList` ["evidence-incomplete", "review-posted"]
      case Map.elems (boardTargets board) of
        [first, second] -> first `shouldNotBe` second
        names -> expectationFailure ("expected two targets, found " <> show (length names))
      mapM_ (\name -> (name `elem` boardForbidden board) `shouldBe` False) (Map.elems (boardTargets board))
      mapM_ (\name -> maybe (pure ()) (\value -> (value `elem` boardForbidden board) `shouldBe` False) name) (boardMayChangeFrom board)
      boardForbidden board `shouldSatisfy` (not . null)
      boardProjectNumber board `shouldSatisfy` (> 0)
      T.null (boardOrg board) `shouldBe` False
      T.null (boardField board) `shouldBe` False
      T.null (boardProjectTitle board) `shouldBe` False
