module Dfreview.RegexSpec (spec) where

import Data.Map.Strict qualified as Map
import Dfreview.Regex
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Regex" $ do
  it "names the capturing groups of a pattern in order" $
    groupNames "(a)(?:b)(?<n>c)[(](?<=x)\\(" `shouldBe` [Nothing, Just "n"]

  it "reads the named groups of the gate list's patterns" $
    namedCaptures (regexI "In favor: `(?<pct>\\d+(?:\\.\\d+)?)%`") "in favor: `66.7%` so far"
      `shouldBe` Just (Map.fromList [("pct", "66.7")])

  it "matches without case only when asked to" $ do
    matches (regexI "\\bmilestone\\b") "Milestone 2" `shouldBe` True
    matches (regex "\\bmilestone\\b") "Milestone 2" `shouldBe` False

  it "gives the groups of every match" $
    allCaptures (regex "(\\w+)/(\\w+)#(\\d+)") "see a/b#1 and c/d#22" `shouldBe` [["a", "b", "1"], ["c", "d", "22"]]
