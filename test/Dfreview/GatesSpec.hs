-- | Where the gate on the champion's endorsement takes the board from.
module Dfreview.GatesSpec (spec) where

import Data.Aeson (parseJSON)
import Data.Aeson.Types (parseEither)
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Board.TestAnswers (boardWith, onBoard)
import Dfreview.Config (Root (..))
import Dfreview.Gates (GateEnv (..), runGates)
import Dfreview.Gates.ChampionSpec (readableBoard)
import Dfreview.StandIn (answering, milestoneIssue)
import Dfreview.Types.Gate (GateResult (..))
import Dfreview.Types.People (People (..))
import Dfreview.Types.TestMilestone (milestone)
import Test.Hspec

spec :: Spec
spec = describe "runGates" $
  it "decides on the champion's endorsement by the board that an earlier job read, and reads the board when no job did" $ do
    issue <- either fail pure (parseEither parseJSON (milestoneIssue (UTCTime (fromGregorian 2026 12 1) 0) 7 ""))
    (gh, _) <- answering (boardWith [onBoard "Ready for Vote"] [])
    let env =
          GateEnv
            { gateRoot = Root "."
            , gateGitHub = gh
            , gateIssue = issue
            , gateBoard = Nothing
            , gateComments = []
            , gateSpec = milestone
            , gateDelivery = []
            , gateChampions = ["a-champion"]
            , gateGrantees = []
            , gatePeople = People Map.empty
            }
        endorsement given = do
          gates <- runGates env{gateBoard = given}
          pure [gateSummary gate | gate <- gates, gateId gate == "champion-endorsement"]
    endorsement (Just (Left "the project is closed"))
      `shouldReturn` ["No delivery report was found, so the bot cannot compare the champion's comments with it. The board could not be read: the project is closed."]
    endorsement (Just (Right readableBoard))
      `shouldReturn` ["No delivery report was found, so the bot cannot compare the champion's comments with it. The board shows In Progress."]
    endorsement Nothing
      `shouldReturn` ["The board shows Ready for Vote, and the bot found no record of who set it. The champion is a-champion."]
