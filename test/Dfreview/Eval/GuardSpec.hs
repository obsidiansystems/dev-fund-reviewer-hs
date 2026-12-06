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

    it "reads nothing into a word that is not a reference" $ do
      refsIn "no numbers here" `shouldBe` []
      refsIn "version 1.2" `shouldBe` []

  describe "bareTokensIn" $ do
    it "finds a bare number equal to a held-out one" $
      bareTokensIn "the limit is 250 tests" [250] `shouldBe` [250]

    it "leaves a number that is not held out" $
      bareTokensIn "the limit is 300 tests" [250] `shouldBe` []

    it "does not read the part after a decimal point" $
      bareTokensIn "1.250 percent" [250] `shouldBe` []

    it "reads a percent escape as a separator" $
      bareTokensIn "canton-foundation%7Crepo%7C250" [250] `shouldBe` [250]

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
