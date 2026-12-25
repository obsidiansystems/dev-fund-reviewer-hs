-- | "Dfreview.Text": how a list counts the names it leaves out, and the one
-- line a failure is shown by.
module Dfreview.TextSpec (spec) where

import Control.Exception (toException)
import Control.Monad (forM_)
import Dfreview.Text (failureLine, more, upTo)
import Network.HTTP.Client qualified as Client
import Test.Hspec

spec :: Spec
spec = do
  describe "more" $
    it "counts the names that a list leaves out after its first two, and adds nothing when it leaves none out" $
      map (upTo 2 more) [["a", "b", "c", "d"], ["a", "b"]] `shouldBe` ["a, b and 2 more", "a and b"]
  describe "failureLine" failureLineSpec

failureLineSpec :: Spec
failureLineSpec = do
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
