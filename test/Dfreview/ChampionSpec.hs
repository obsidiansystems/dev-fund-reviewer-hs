-- | The champion rules: the Champion line's logins, its name against the
-- listed reviewers, and the proposal PR's assignees.
module Dfreview.ChampionSpec (spec) where

import Data.Map.Strict qualified as Map
import Dfreview.Champion
import Dfreview.Types.Milestone (SpecSource (..))
import Dfreview.Types.Milestone qualified as M
import Dfreview.Types.People
import Test.Hspec

-- | Two listed reviewers: a committee member whose name the line may use,
-- and a Foundation reviewer.
people :: People
people =
  People
    { peopleByLogin =
        Map.fromList
          [
            ( "alice-dev"
            , Person
                { personLogin = "alice-dev"
                , personName = Just "Alice Dev"
                , personRoles = [Committee]
                , personOrgs = []
                , personTeam = Nothing
                }
            )
          ,
            ( "bob-foundation"
            , Person
                { personLogin = "bob-foundation"
                , personName = Just "Bob Foundation"
                , personRoles = [Foundation]
                , personOrgs = []
                , personTeam = Nothing
                }
            )
          ]
    }

spec :: Spec
spec = do
  describe "Dfreview.Champion" $ do
    it "takes the @login@s of the Champion line first" $ do
      let spec' =
            emptyMilestone
              { M.specChampionLine = Just "@Alice-Dev and @bob-foundation"
              }
      championOf people [] spec' `shouldBe` Just ["Alice-Dev", "bob-foundation"]

    it "takes the line's name when exactly one listed reviewer has it" $ do
      let spec' = emptyMilestone{M.specChampionLine = Just "Alice Dev"}
      championOf people [] spec' `shouldBe` Just ["alice-dev"]

    it "takes a name of one word for nobody" $ do
      let spec' = emptyMilestone{M.specChampionLine = Just "Alice"}
      championOf people [] spec' `shouldBe` Nothing

    it "takes nobody when the name is not a listed reviewer's" $ do
      let spec' = emptyMilestone{M.specChampionLine = Just "Carol Missing"}
      championOf people [] spec' `shouldBe` Nothing

    it "takes a line that names nothing for no champion, so the assignees rule reads" $ do
      let spec' = emptyMilestone{M.specChampionLine = Just "the proposal's authors"}
      championOf people [] spec' `shouldBe` Nothing

    it "takes the proposal PR's assignees who are committee or foundation" $ do
      assigneeChampions people ["carol-grantee"] "alice-dev" ["bob-foundation", "carol-grantee", "dave-other"]
        `shouldBe` ["bob-foundation"]

    it "never takes the PR's author for its champion by the assignees" $
      assigneeChampions people [] "alice-dev" ["alice-dev"] `shouldBe` []

    it "never takes a bot or someone with no role for its champion" $ do
      assigneeChampions people [] "alice-dev" ["a-bot[bot]"] `shouldBe` []
      assigneeChampions people [] "alice-dev" ["dave-other"] `shouldBe` []
  where
    emptyMilestone =
      M.Spec
        { M.specSource = FromProposal
        , M.specMilestone = Nothing
        , M.specCriteria = []
        , M.specNotJudged = []
        , M.specProposal = Nothing
        , M.specChampionLine = Nothing
        , M.specOrganization = Nothing
        , M.specNotes = []
        }
