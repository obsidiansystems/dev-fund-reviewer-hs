module Dfreview.Job.GatesSpec (spec) where

import Data.Map.Strict qualified as Map
import Dfreview.Job.Gates (peopleOf)
import Dfreview.Types.People (FundLists (..), ListsSource (..), People (..), Person (..), Role (..), noTagging)
import Test.Hspec

-- | Lists with no one on them, read from the Fund's repository.
noLists :: FundLists
noLists = FundLists{listsPeople = People Map.empty, listsTagging = noTagging, listsGrants = [], listsSource = ListsFund}

-- | One listed reviewer.
someone :: People
someone = People (Map.fromList [("reviewer", Person{personLogin = "reviewer", personName = Nothing, personRoles = [Sig], personOrgs = [], personTeam = Nothing})])

spec :: Spec
spec = describe "Dfreview.Job.Gates" $ describe "peopleOf" $ do
  it "keeps the listed people, with no note" $
    peopleOf (Right noLists{listsPeople = someone}) `shouldBe` (someone, [])

  it "says that no reviewer was listed, and where the lists came from" $ do
    peopleOf (Right noLists)
      `shouldBe` (People Map.empty, ["No reviewer was listed in the Fund's repository, so a champion the board names cannot be matched to a login."])
    snd (peopleOf (Right noLists{listsSource = ListsExamples "examples/people.json"}))
      `shouldBe` ["No reviewer was listed in the bot's own example list examples/people.json, so a champion the board names cannot be matched to a login."]

  it "runs the gates with no one when the lists cannot be read, and says why" $
    peopleOf (Left "HTTP 404")
      `shouldBe` (People Map.empty, ["The people lists could not be read, so the gates ran with no listed reviewer: HTTP 404"])
