-- | "Dfreview.Text": which lines a shell reads as one, a text without the
-- white space that lays it out or without its middle, how a list counts the
-- names it leaves out or gives only the first and the last, which comment is
-- only a command, and the one line a failure is shown by.
module Dfreview.TextSpec (spec) where

import Control.Exception (toException)
import Control.Monad (forM_)
import Dfreview.Text (cutMiddle, failureLine, firstToLast, isFence, joinedLines, more, oneLine, onlyCommand, squashedLines, upTo)
import Network.HTTP.Client qualified as Client
import Test.Hspec

spec :: Spec
spec = do
  describe "joinedLines" $ do
    it "puts a line that ends in a backslash with the next, two or more together, and leaves any other alone" $
      joinedLines "a \\\nb\n\nc \\\r\nd \\\ne" `shouldBe` [["a ", "b"], [""], ["c ", "d ", "e"]]

    it "joins no line to a fence of a code block, and the last line of a text to nothing" $
      joinedLines "a \\\n```\nb \\" `shouldBe` [["a \\"], ["```"], ["b \\"]]

  describe "isFence" $
    it "knows a line that starts with three backquotes or tildes, also after blanks, and no other" $
      map isFence ["```bash", "  ~~~", "`dpm build`", "see ```"] `shouldBe` [True, True, False, False]

  describe "squashedLines" $
    it "makes one space of a run of white space, and leaves out a line that holds nothing else" $
      squashedLines " a \t b\n\n \xa0\nc\r\n" `shouldBe` "a b\nc"

  describe "oneLine" $
    it "puts a text on one line, with one blank between its words and none around them" $
      oneLine " a \t b\n\n \xa0\nc\r\n" `shouldBe` "a b c"

  describe "cutMiddle" $
    it "puts an ellipsis in place of the middle of a text that is too long, and leaves any other whole" $
      map (cutMiddle 6 2) ["abcdefgh", "abcdef"] `shouldBe` ["abc…gh", "abcdef"]

  describe "more" $
    it "counts the names that a list leaves out after its first two, and adds nothing when it leaves none out" $
      map (upTo 2 more) [["a", "b", "c", "d"], ["a", "b"]] `shouldBe` ["a, b and 2 more", "a and b"]

  describe "firstToLast" $
    it "gives several names by the first and the last, one alone as it is, and none as nothing" $
      map firstToLast [["A2", "A3", "A4"], ["A2", "A3"], ["A2"], []] `shouldBe` ["A2 to A4", "A2 to A3", "A2", ""]

  describe "onlyCommand" $
    it "holds for a command alone or with logins after it, and not for a mark on the bot's report, a comment that says more or an empty one" $ do
      map onlyCommand ["/verify", "/verify @acme-dev\r\n", "/vote"] `shouldBe` [True, True, True]
      map onlyCommand ["/wrong A2 The log is linked in the report.", "/verify\n\nThe evidence holds.", "The evidence holds.", ""] `shouldBe` replicate 4 False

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
