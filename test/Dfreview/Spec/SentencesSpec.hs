module Dfreview.Spec.SentencesSpec (spec) where

import Data.Text (Text)
import Dfreview.Markdown (seen)
import Dfreview.Spec.Sentences
import Test.Hspec

split :: Text -> [Text]
split = sentences . seen

spec :: Spec
spec = describe "Dfreview.Spec.Sentences" $ do
  it "does not end a sentence at an abbreviation" $
    split "Tests run on Linux, e.g. in CI. They pass."
      `shouldBe` ["Tests run on Linux, e.g. in CI.", "They pass."]

  it "ends a sentence after a number" $
    split "The list holds 20. The next sentence follows."
      `shouldBe` ["The list holds 20.", "The next sentence follows."]

  it "keeps a dotted token together" $
    split "The release is v1.2.0. Then it ships."
      `shouldBe` ["The release is v1.2.0.", "Then it ships."]

  it "does not end a sentence inside inline code" $
    split "Run `make test. All` first. Then tag the release."
      `shouldBe` ["Run make test. All first.", "Then tag the release."]

  it "ends no sentence before a small letter" $
    split "It supports v2. and later versions. That is all."
      `shouldBe` ["It supports v2. and later versions.", "That is all."]
