-- | "Dfreview.Text": the helpers no other spec goes through.
module Dfreview.TextSpec (spec) where

import Control.Exception (toException)
import Dfreview.Text (failureLine)
import Network.HTTP.Client qualified as Client
import Test.Hspec

spec :: Spec
spec = describe "failureLine" $ do
  it "gives the HTTP client's reason, not the request it shows first" $
    failureLine (toException (Client.HttpExceptionRequest Client.defaultRequest Client.ResponseTimeout))
      `shouldBe` "ResponseTimeout"

  it "gives the first line of any other failure" $
    failureLine (toException (userError "no such file\nsee the log")) `shouldBe` "user error (no such file"
