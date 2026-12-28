module Dfreview.RegexSpec (spec) where

import Data.Map.Strict qualified as Map
import Dfreview.Regex
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Regex" $ do
  it "reads the named groups of a pattern from a file, among groups without a name" $ do
    compiled <- compileRegex "(in favor): `(?<pct>\\d+(?:\\.\\d+)?)%`(?: of (?<of>\\d+))?"
    fmap (\r -> namedCaptures r "In favor: `66.7%` of 12 so far") compiled
      `shouldBe` Right (Just (Map.fromList [("pct", "66.7"), ("of", "12")]))

  it "reads the named groups of every match of a pattern from a file" $ do
    compiled <- compileRegex "(?<repo>\\w+/\\w+)#(?<n>\\d+)"
    fmap (\r -> allNamedCaptures r "see a/b#1 and c/d#22") compiled
      `shouldBe` Right [Map.fromList [("repo", "a/b"), ("n", "1")], Map.fromList [("repo", "c/d"), ("n", "22")]]

  it "says why a pattern from a file is not one" $ do
    compiled <- compileRegex "(unclosed"
    either (const True) (const False) compiled `shouldBe` True

  it "matches without case only when asked to" $ do
    matches (regexI "\\bmilestone\\b") "Milestone 2" `shouldBe` True
    matches (regex "\\bmilestone\\b") "Milestone 2" `shouldBe` False

  it "gives the group of the first match, and none for a text without a match" $ do
    capture (regex "#(\\d+)") "see a/b#1 and c/d#22" `shouldBe` Just "1"
    capture (regex "#(\\d+)") "see a/b" `shouldBe` Nothing

  it "gives the groups of every match" $
    allCaptures (regex "(\\w+)/(\\w+)#(\\d+)") "see a/b#1 and c/d#22" `shouldBe` [["a", "b", "1"], ["c", "d", "22"]]

  it "gives the group of the alternative that matched, and nothing for a match with none" $
    filledGroups (regex "#(\\d+)|@(\\w+)|!") "#12 @b !" `shouldBe` ["12", "b"]
