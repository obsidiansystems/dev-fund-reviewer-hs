module Dfreview.PageSpec (spec) where

import Dfreview.Http (Response (..))
import Dfreview.Page (answeredPage, htmlToText)
import Test.Hspec

spec :: Spec
spec = do
  describe "htmlToText" htmlToTextSpec
  describe "answeredPage" $
    it "gives the address that answered after redirects, with the text a reader sees there" $
      answeredPage Response{responseStatus = 200, responseBody = "<p>The lab uses the Widget daily.</p>", responseCut = False, responseUrl = "https://elsewhere.example/page", responseContentType = "text/html"}
        `shouldBe` Right ("https://elsewhere.example/page", "The lab uses the Widget daily.")

htmlToTextSpec :: Spec
htmlToTextSpec = do
  it "keeps the words a reader sees and drops head, script and style" $
    htmlToText "<html><head><title>T</title></head><body><h1>Title</h1><p>Some   words &amp; more</p><script>bad()</script><style>p{}</style>tail</body></html>"
      `shouldBe` "Title\nSome words & more\ntail"
  it "puts each list item and each table cell on its own line" $
    htmlToText "<ul><li>one</li><li>two</li></ul><table><tr><td>a</td><td>b</td></tr></table>"
      `shouldBe` "one\ntwo\na\nb"
  it "decodes a non-breaking space and collapses it like a space" $
    htmlToText "<p>a&nbsp;b</p>" `shouldBe` "a b"
  it "has no text for a page that holds none" $
    htmlToText "<html><body><script>var x = 1;</script></body></html>" `shouldBe` ""
