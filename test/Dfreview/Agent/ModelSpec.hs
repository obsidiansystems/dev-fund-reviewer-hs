-- | Whether the model passes call the model, and with which key.
module Dfreview.Agent.ModelSpec (spec) where

import Dfreview.Agent.Model (modelKey)
import Test.Hspec

spec :: Spec
spec = describe "modelKey" $ do
  it "calls no model when the key is missing, empty or only blanks" $ do
    modelKey Nothing Nothing `shouldBe` Left "no model credentials"
    modelKey Nothing (Just "") `shouldBe` Left "no model credentials"
    modelKey Nothing (Just " \n") `shouldBe` Left "no model credentials"

  it "calls the model with the key that is set, without the white space around it" $ do
    modelKey Nothing (Just "sk-example\n") `shouldBe` Right "sk-example"
    modelKey (Just "") (Just "sk-example") `shouldBe` Right "sk-example"

  it "calls no model when DFREVIEW_AGENT is off, though a key is set" $
    modelKey (Just "off") (Just "sk-example") `shouldBe` Left "the model is switched off"
