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

-- | Three listed reviewers: a committee member whose name the line may use,
-- a Foundation reviewer, and one listed with a name of one word.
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
          ,
            ( "dana-example"
            , Person
                { personLogin = "dana-example"
                , personName = Just "Dana"
                , personRoles = [Committee]
                , personOrgs = ["Sample Foundation", "Example Labs"]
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
      let named = championOf people{peopleByLogin = Map.insert "alice-two" namesake (peopleByLogin people)} []
          namesake = Person{personLogin = "alice-two", personName = Just "Alice Dev", personRoles = [], personOrgs = [], personTeam = Nothing}
      map (stating (championOf people [])) ["Alice Dev", "Alice Dev, Example Labs", "Alice Dev (SIG lead, Example Labs)"]
        `shouldBe` replicate 3 (Just ["alice-dev"])
      stating named "Alice Dev, Example Labs" `shouldBe` Nothing

    it "takes a name of one word only with an organization of the reviewer who has it, and one word that is a listed login alone too" $
      map (stating (championOf people [])) ["Dana, Example Labs", "Dana (Example Labs Ltd)", "Dana", "Dana, Acme", "Alice", "Alice-Dev", "alice-dev, Acme"]
        `shouldBe` [Just ["dana-example"], Just ["dana-example"], Nothing, Nothing, Nothing, Just ["alice-dev"], Just ["alice-dev"]]

    it "takes a reviewer listed with no name, or with one word and no organization, by the login alone, in any letter case, and nobody for a line that starts with a bracket" $ do
      let dana = Person{personLogin = "Dana-Example", personName = Just "Dana", personRoles = [Committee], personOrgs = [], personTeam = Nothing}
          erin = dana{personLogin = "erin-example", personName = Nothing}
          listed = People{peopleByLogin = Map.fromList [("dana-example", dana), ("erin-example", erin)]}
      map (stating (championOf listed [])) ["Dana", "Dana, Example Labs", "(to be named)", "dana-example", "Erin-Example"]
        `shouldBe` [Nothing, Nothing, Nothing, Just ["Dana-Example"], Just ["erin-example"]]

    it "takes nobody when the name is not a listed reviewer's" $ do
      let spec' = emptyMilestone{M.specChampionLines = ["Carol Missing"]}
      championOf people [] spec' `shouldBe` Nothing

    it "takes a name that the line writes with an accent and the list without it" $
      championOf people [] emptyMilestone{M.specChampionLines = ["Alic\xe9 Dev, Example Labs"]} `shouldBe` Just ["alice-dev"]

    it "takes a line that names nothing for no champion, so the assignees rule reads" $ do
      let spec' = emptyMilestone{M.specChampionLines = ["the proposal's authors"]}
      championOf people [] spec' `shouldBe` Nothing

    it "takes no champion field at all for no champion" $ do
      championOf people [] emptyMilestone `shouldBe` Nothing

    -- A proposal that states its champion in its table of fields and again in
    -- its prose states one champion.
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

  describe "namedReviewer" $
    it "gives the login of the one listed reviewer whose name starts the line, in any letter case and with any spaces, and none for other words" $
      map (namedReviewer people) ["ALICE  dev, Acme", "dana (Example Labs)", "the proposal's authors"]
        `shouldBe` [Just "alice-dev", Just "dana-example", Nothing]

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
    -- what a rule makes of a proposal with this one Champion line
    stating rule line = rule emptyMilestone{M.specChampionLines = [line]}
