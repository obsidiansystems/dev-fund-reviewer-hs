-- | Tests of the guarded reader of web pages.
module Dfreview.HttpSpec (spec) where

import Dfreview.Http (Http (..), httpGet)
import Network.HTTP.Client qualified as Client
import Test.Hspec (Spec, describe, it, shouldReturn)

spec :: Spec
spec = describe "httpGet" $
  it "says of a page that could not be read the reason alone, not the request" $ do
    -- this client has no TLS, so the read fails before anything is sent
    manager <- Client.newManager Client.defaultManagerSettings
    httpGet Http{httpManager = manager, httpMaxBytes = 0} "https://1.1.1.1/docs"
      `shouldReturn` Left "could not read https://1.1.1.1/docs: TlsNotSupported"
