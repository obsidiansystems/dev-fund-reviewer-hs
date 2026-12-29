module Dfreview.Eval.GuardSpec (spec) where

import Data.Set qualified as Set
import Dfreview.Eval.Guard
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Eval.Guard" $ do
  describe "refsIn" $ do
    it "finds #N, with an optional repo before the mark" $
      refsIn "see #250 and canton-dev-fund#221" `shouldBe` [221, 250]

    it "finds issues/N and pull/N in an address" $
      refsIn "https://github.com/canton-foundation/canton-dev-fund/issues/554 and .../pull/468"
        `shouldBe` [468, 554]

    it "finds issue N and milestone issue N" $ do
      refsIn "issue 554" `shouldBe` [554]
      refsIn "milestone issue 468" `shouldBe` [468]

    it "finds a list after a plural" $
      refsIn "issues 386, 387 and 389" `shouldBe` [386, 387, 389]

    it "finds a range of #N references" $
      refsIn "#468–#471" `shouldBe` [468, 469, 470, 471]

    it "finds a reference in a file path" $
      refsIn "knowledge/canton/issues/12.md" `shouldContain` [12]

    it "reads a #N that a digit stands right before" $
      refsIn "PR 78 #468" `shouldBe` [468]

    it "reads no range longer than 200, nor one that runs down, only its two ends" $ do
      refsIn "#100–#400" `shouldBe` [100, 400]
      refsIn "#471–#468" `shouldBe` [468, 471]

    it "reads the two ends of a list joined by to, and not the numbers between" $
      refsIn "issues 386 to 389" `shouldBe` [386, 389]

    it "needs three digits after the word issue" $
      refsIn "issue 12" `shouldBe` []

    it "reads nothing into a word that is not a reference" $ do
      refsIn "no numbers here" `shouldBe` []
      refsIn "version 1.2" `shouldBe` []

  describe "bareTokensIn" $ do
    it "finds a bare number equal to a held-out one" $
      bareTokensIn "the limit is 250 tests" (Set.fromList [250]) `shouldBe` [250]

    it "leaves a number that is not held out" $
      bareTokensIn "the limit is 300 tests" (Set.fromList [250]) `shouldBe` []

    it "does not read the part after a decimal point" $
      bareTokensIn "1.250 percent" (Set.fromList [250]) `shouldBe` []

    it "reads no number with a leading zero, nor 0" $
      bareTokensIn "0250 and 0" (Set.fromList [250, 0]) `shouldBe` []

    it "reads a percent escape as a separator" $
      bareTokensIn "canton-foundation%7Crepo%7C250" (Set.fromList [250]) `shouldBe` [250]

  describe "guardHits" $ do
    it "finds a held-out number in the text and in the path" $ do
      let hits = guardHits (Set.fromList [250]) "knowledge/notes/250.md" "see #250 for the detail"
      length hits `shouldBe` 2
      case hits of
        (pathHit : textHit : _) -> do
          hitLine pathHit `shouldBe` 0
          hitNumber textHit `shouldBe` 250
        _ -> expectationFailure "expected a path hit and a text hit"

    it "leaves a number that is not held out" $
      guardHits (Set.fromList [250]) "knowledge/notes.md" "see #554" `shouldBe` []

    it "gives the line a number is on, trimmed" $
      map (\h -> (hitLine h, hitMatch h)) (guardHits (Set.fromList [250]) "prompts/a.md" "one\n  see #250  \nthree")
        `shouldBe` [(2, "see #250")]

    it "gives one hit for a number a line holds twice" $
      length (guardHits (Set.fromList [250]) "prompts/a.md" "#250 and 250") `shouldBe` 1

  describe "guardFiles" $
    it "gives every file's hits, ordered by file, each file's own in their order" $
      map (\h -> (hitFile h, hitLine h)) (guardFiles (Set.fromList [250, 554]) [("prompts/b.md", "#554\n#250"), ("criteria/a.json", "250"), ("knowledge/c.md", "nothing")])
        `shouldBe` [("criteria/a.json", 1), ("prompts/b.md", 1), ("prompts/b.md", 2)]

  describe "rootProblem" $ do
    it "accepts a root that lacks none of the required folders" $
      rootProblem "/bot" [] `shouldBe` Nothing

    it "refuses a root that lacks one, naming the folders it needs" $
      rootProblem "/elsewhere" ["prompts"]
        `shouldBe` Just "/elsewhere has no knowledge/, criteria/ and prompts/ folders, so it is not the bot repository; pass its root"
