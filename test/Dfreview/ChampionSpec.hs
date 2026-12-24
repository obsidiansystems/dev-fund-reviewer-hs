-- | The champion rules: the Champion line's logins, its name against the
-- listed reviewers, and the proposal PR's assignees.
module Dfreview.ChampionSpec (spec) where

import Data.Map.Strict qualified as Map
import Dfreview.Champion
import Dfreview.StandIn (answering, errorStarting, pullAnswers, unreadable)
import Dfreview.Types.Milestone qualified as M
import Dfreview.Types.People
import Dfreview.Types.TestMilestone (milestone, openProposal)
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
              { M.specChampionLines = ["@Alice-Dev and @bob-foundation"]
              }
      championOf people [] spec' `shouldBe` Just ["Alice-Dev", "bob-foundation"]

    it "takes the line's name when exactly one listed reviewer has it" $ do
      let spec' = emptyMilestone{M.specChampionLines = ["Alice Dev"]}
      championOf people [] spec' `shouldBe` Just ["alice-dev"]

    it "takes a name of one word for nobody" $ do
      let spec' = emptyMilestone{M.specChampionLines = ["Alice"]}
      championOf people [] spec' `shouldBe` Nothing

    it "takes nobody when the name is not a listed reviewer's" $ do
      let spec' = emptyMilestone{M.specChampionLines = ["Carol Missing"]}
      championOf people [] spec' `shouldBe` Nothing

    it "takes a line that names nothing for no champion, so the assignees rule reads" $ do
      let spec' = emptyMilestone{M.specChampionLines = ["the proposal's authors"]}
      championOf people [] spec' `shouldBe` Nothing

    it "takes no champion field at all for no champion" $ do
      championOf people [] emptyMilestone `shouldBe` Nothing

    -- A proposal that states its champion in its table of fields and again in
    -- its prose states one champion. Joined into one line the two are a name no
    -- reviewer has, and the champion the proposal named was lost.
    it "finds the champion a proposal states twice, in its table and in its prose" $ do
      let spec' = emptyMilestone{M.specChampionLines = ["Alice Dev", "Alice Dev (SIG lead)"]}
      championOf people [] spec' `shouldBe` Just ["alice-dev"]

    it "finds both champions of a proposal that names its co-champion apart" $ do
      let spec' = emptyMilestone{M.specChampionLines = ["Alice Dev", "Bob Foundation"]}
      championOf people [] spec' `shouldBe` Just ["alice-dev", "bob-foundation"]

    it "keeps the co-champion named in words when another statement names a @login@" $ do
      let spec' = emptyMilestone{M.specChampionLines = ["@alice-dev", "Bob Foundation"]}
      championOf people [] spec' `shouldBe` Just ["alice-dev", "bob-foundation"]

    it "takes the proposal PR's assignees who are committee or foundation" $ do
      assigneeChampions people ["carol-grantee"] "alice-dev" ["bob-foundation", "carol-grantee", "dave-other"]
        `shouldBe` ["bob-foundation"]

    it "never takes the PR's author for its champion by the assignees" $
      assigneeChampions people [] "alice-dev" ["alice-dev"] `shouldBe` []

    it "never takes a bot or someone with no role for its champion" $ do
      assigneeChampions people [] "alice-dev" ["a-bot[bot]"] `shouldBe` []
      assigneeChampions people [] "alice-dev" ["dave-other"] `shouldBe` []

  describe "findChampions" $ do
    it "takes the proposal PR's assignees who are committee or foundation when the proposal names no champion" $ do
      (gh, _) <- answering (pullAnswers 12 [] ["alice-dev", "bob-foundation", "dave-other"])
      findChampions gh people [] emptyMilestone{M.specProposal = Just openProposal} `shouldReturn` ["bob-foundation"]

    it "reads no assignees when the proposal names its champion" $ do
      gh <- unreadable
      findChampions gh people [] emptyMilestone{M.specChampionLines = ["@alice-dev"], M.specProposal = Just openProposal} `shouldReturn` ["alice-dev"]

    it "fails when the assignees of the proposal PR cannot be read" $ do
      gh <- unreadable
      findChampions gh people [] emptyMilestone{M.specProposal = Just openProposal}
        `shouldThrow` errorStarting "the assignees of the proposal PR could not be read"
  where
    emptyMilestone = milestone{M.specMilestone = Nothing, M.specOrganization = Nothing}
