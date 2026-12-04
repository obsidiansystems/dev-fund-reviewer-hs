module Dfreview.Spec.SentencesSpec (spec) where

import Dfreview.Spec.Sentences
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Spec.Sentences" $ do
  it "does not end a sentence at an abbreviation" $
    sentences "Tests run on Linux, e.g. in CI. They pass."
      `shouldBe` ["Tests run on Linux, e.g. in CI.", "They pass."]

  it "ends a sentence after a number" $
    sentences "The list holds 20. The next sentence follows."
      `shouldBe` ["The list holds 20.", "The next sentence follows."]

  it "keeps a dotted token together" $
    sentences "The release is v1.2.0. Then it ships."
      `shouldBe` ["The release is v1.2.0.", "Then it ships."]
