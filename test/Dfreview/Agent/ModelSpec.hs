-- | Whether the model passes call the model, with which key, and what they
-- quote of an error of its API.
module Dfreview.Agent.ModelSpec (spec) where

import Data.Aeson (encode, object, (.=))
import Data.Text qualified as T
import Dfreview.Agent.Model (apiMessage, modelKey)
import Test.Hspec

spec :: Spec
spec = do
  describe "modelKey" $ do
    it "calls no model when the key is missing, empty or only blanks" $ do
      modelKey Nothing Nothing `shouldBe` Left "no model credentials"
      modelKey Nothing (Just "") `shouldBe` Left "no model credentials"
      modelKey Nothing (Just " \n") `shouldBe` Left "no model credentials"

    it "calls the model with the key that is set, without the white space around it" $ do
      modelKey Nothing (Just "sk-example\n") `shouldBe` Right "sk-example"
      modelKey (Just "") (Just "sk-example") `shouldBe` Right "sk-example"

    it "calls no model when DFREVIEW_AGENT is off, though a key is set" $
      modelKey (Just "off") (Just "sk-example") `shouldBe` Left "the model is switched off"

  describe "apiMessage" $ do
    it "gives the message of an error of the API, and none for an answer of another form" $ do
      apiMessage "{\"type\":\"error\",\"error\":{\"type\":\"authentication_error\",\"message\":\"invalid x-api-key\"}}" `shouldBe` Just "invalid x-api-key"
      apiMessage "{\"type\":\"error\",\"error\":{\"type\":\"permission_error\",\"message\":\"Your API key does not have permission to use the specified resource.\"}}" `shouldBe` Just "Your API key does not have permission to use the specified resource"
      apiMessage "<h1>Forbidden</h1>" `shouldBe` Nothing
      apiMessage "{}" `shouldBe` Nothing

    it "cuts a message at 300 characters" $
      apiMessage (encode (object ["error" .= object ["message" .= T.replicate 301 "a"]])) `shouldBe` Just (T.replicate 300 "a")
