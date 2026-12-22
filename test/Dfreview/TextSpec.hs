-- | "Dfreview.Text": the one line a failure is shown by.
module Dfreview.TextSpec (spec) where

import Control.Exception (toException)
import Control.Monad (forM_)
import Dfreview.Text (failureLine)
import Network.HTTP.Client qualified as Client
import Test.Hspec

spec :: Spec
spec = describe "failureLine" $ do
  it "gives the HTTP client's reason, not the request it shows first" $
    failureLine (toException (Client.HttpExceptionRequest Client.defaultRequest Client.ResponseTimeout))
      `shouldBe` "ResponseTimeout"

  it "gives a reason that holds what the server sent by its name alone" $
    forM_ [(Client.InvalidStatusLine "any text", "InvalidStatusLine"), (Client.InvalidHeader "any text", "InvalidHeader"), (Client.TooManyRedirects [], "TooManyRedirects")] $ \(why, name) ->
      failureLine (toException (Client.HttpExceptionRequest Client.defaultRequest why)) `shouldBe` name

  it "gives the address and the reason when the HTTP client could not read an address" $
    failureLine (toException (Client.InvalidUrlException "api.github.com/user" "Invalid URL"))
      `shouldBe` "InvalidUrlException \"api.github.com/user\" \"Invalid URL\""

  it "gives the first line of any other failure" $
    failureLine (toException (userError "no such file\nsee the log")) `shouldBe` "user error (no such file"
