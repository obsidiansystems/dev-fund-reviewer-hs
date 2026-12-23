-- | Tests of the guarded reader of web pages: where it follows a redirect,
-- and what it says of a page that could not be read.
module Dfreview.HttpSpec (spec) where

import Dfreview.Http (Http (..), httpGet, redirectTarget)
import Network.HTTP.Client qualified as Client
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec = do
  describe "redirectTarget" $ do
    it "follows a redirect to a path on the same host" $
      redirectTarget answered "/docs/setup"
        `shouldBe` Just "https://team.example/docs/setup"
    it "follows a redirect to another host" $
      redirectTarget answered "https://other.example/docs" `shouldBe` Just "https://other.example/docs"
    it "reads an address with a letter outside ASCII" $
      redirectTarget answered "/r\xc3\xa9sum\xc3\xa9" `shouldBe` Just "https://team.example/résumé"
    it "does not follow an address that is not UTF-8 text" $
      redirectTarget answered "/\xff" `shouldBe` Nothing
  describe "httpGet" $
    it "says of a page that could not be read the reason alone, not the request" $ do
      -- this client has no TLS, so the read fails before anything is sent
      manager <- Client.newManager Client.defaultManagerSettings
      httpGet Http{httpManager = manager, httpMaxBytes = 0, httpSeconds = 10} "https://1.1.1.1/docs"
        `shouldReturn` Left "could not read https://1.1.1.1/docs: TlsNotSupported"
  where
    answered = Client.parseRequest_ "https://team.example/start"
