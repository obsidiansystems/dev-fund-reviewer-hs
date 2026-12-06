module Dfreview.Eval.CompositionSpec (spec) where

import Data.Set qualified as Set
import Dfreview.Eval.Composition
import Test.Hspec

-- | A scored milestone, with or without LocalNet steps.
scored :: Bool -> Int -> Measured
scored localnet issue = Measured{measuredIssue = issue, measuredRevealed = True, measuredLocalnet = localnet}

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
    let unrevealed = Measured{measuredIssue = 10, measuredRevealed = False, measuredLocalnet = False}
        result = made (scored False 900 : unrevealed : take 9 others)
    compositionUnrevealed result `shouldBe` [10]
    length (compositionOther result) `shouldBe` 9
    meetsComposition result `shouldBe` False

  it "is not enough while there is no draw to show what is held out" $
    meetsComposition (composition (Set.fromList [900]) Set.empty Nothing (scored False 900 : others)) `shouldBe` False
