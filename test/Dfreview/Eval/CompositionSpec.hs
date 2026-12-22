module Dfreview.Eval.CompositionSpec (spec) where

import Data.Set qualified as Set
import Dfreview.Eval.Composition
import Test.Hspec

-- | A scored milestone, with or without LocalNet steps, whose run the
-- grader started.
scored :: Bool -> Int -> Measured
scored localnet issue =
  Measured
    { measuredIssue = issue
    , measuredMilestone = Nothing
    , measuredRevealed = True
    , measuredLocalnet = localnet
    , measuredStarter = Just "grader"
    , measuredTeamStaff = False
    }

-- | This grant's own issue is 900; 800 is another grant of one of the
-- teams; 700 is held out.
made :: [Measured] -> Composition
made = composition (Set.fromList [900]) (Set.fromList [800, 900]) (Just (Set.fromList [700]))

-- | Ten milestones of other grants, three of them with LocalNet steps.
others :: [Measured]
others = map (scored True) [1, 2, 3] <> map (scored False) [4 .. 10]

spec :: Spec
spec = describe "Dfreview.Eval.Composition" $ do
  it "is enough with the own delivery, ten other milestones and three LocalNet runs" $ do
    let result = made (scored False 900 : others)
    compositionProblems result `shouldBe` []
    compositionOwn result `shouldBe` [900]
    length (compositionOther result) `shouldBe` 10
    compositionLocalnet result `shouldBe` [1, 2, 3]

  it "is not enough without this grant's own delivery" $
    meetsComposition (made others) `shouldBe` False

  it "is not enough with nine other milestones" $
    meetsComposition (made (scored False 900 : drop 1 (reverse others))) `shouldBe` False

  it "is not enough with two LocalNet runs" $
    meetsComposition (made (scored False 900 : scored False 1 : drop 1 others)) `shouldBe` False

  it "does not count a held-out milestone or another grant of the teams" $ do
    let result = made (scored False 900 : scored True 700 : scored True 800 : drop 2 others)
    compositionNotCounted result `shouldBe` [700, 800]
    length (compositionOther result) `shouldBe` 8
    meetsComposition result `shouldBe` False

  it "does not count a milestone the grader has not seen the lines of" $ do
    let unrevealed = (scored False 10){measuredRevealed = False}
        result = made (scored False 900 : unrevealed : take 9 others)
    compositionUnrevealed result `shouldBe` [10]
    length (compositionOther result) `shouldBe` 9
    meetsComposition result `shouldBe` False

  it "does not count a run that staff of either team started or that names nobody, but for this grant's own" $ do
    let byStaff issue = (scored True issue){measuredStarter = Just "staff", measuredTeamStaff = True}
        result = made (byStaff 900 : byStaff 11 : (scored True 12){measuredStarter = Nothing} : drop 1 others)
    compositionOwn result `shouldBe` [900]
    compositionNotCounted result `shouldBe` [11, 12]
    length (compositionOther result) `shouldBe` 9

  it "takes a run whose starter is an empty login as one that names nobody" $
    compositionNotCounted (made (scored False 900 : (scored True 11){measuredStarter = Just ""} : others)) `shouldBe` [11]

  it "counts two issues of one milestone once, by the one with LocalNet steps" $ do
    let twin localnet issue = (scored localnet issue){measuredMilestone = Just "98/1"}
        result = made (scored False 900 : twin False 11 : twin True 12 : drop 3 others)
    compositionNotCounted result `shouldBe` [11]
    compositionLocalnet result `shouldBe` [12]
    length (compositionOther result) `shouldBe` 8

  it "is not enough while there is no draw to show what is held out" $
    meetsComposition (composition (Set.fromList [900]) Set.empty Nothing (scored False 900 : others)) `shouldBe` False

  it "refuses a second run of an issue, which would add its lines again" $ do
    sameIssueProblems (scored False 900 : others) `shouldBe` []
    sameIssueProblems (scored False 900 : (scored True 3){measuredTeamStaff = True} : others)
      `shouldBe` ["more than one run folder is of issue 3, and the score takes one for each issue"]

  it "totals the lines of the milestones that count, and of no other run" $ do
    let runs = scored False 900 : scored True 700 : (scored True 11){measuredTeamStaff = True} : others
    countedLines (made runs) [(m, measuredIssue m) | m <- runs] `shouldBe` 900 : [1 .. 10]
