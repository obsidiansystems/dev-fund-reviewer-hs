-- | Tests of where the guarded reader follows a redirect.
module Dfreview.HttpSpec (spec) where

import Dfreview.Http (redirectTarget)
import Network.HTTP.Client qualified as Client
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "redirectTarget" $ do
  it "follows a redirect to a path on the same host" $
    redirectTarget answered "/docs/setup"
      `shouldBe` Just "https://team.example/docs/setup"
  it "follows a redirect to another host" $
    redirectTarget answered "https://other.example/docs" `shouldBe` Just "https://other.example/docs"
  it "reads an address with a letter outside ASCII" $
    redirectTarget answered "/r\xc3\xa9sum\xc3\xa9" `shouldBe` Just "https://team.example/résumé"
  it "does not follow an address that is not UTF-8 text" $
    redirectTarget answered "/\xff" `shouldBe` Nothing
  where
    answered = Client.parseRequest_ "https://team.example/start"
