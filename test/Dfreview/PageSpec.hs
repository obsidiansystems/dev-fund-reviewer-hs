module Dfreview.PageSpec (spec) where

import Dfreview.Http (Response (..))
import Dfreview.Page (answeredPage, htmlToText)
import Test.Hspec

spec :: Spec
spec = do
  describe "htmlToText" htmlToTextSpec
  describe "answeredPage" $ do
    let page = Response{responseStatus = 200, responseBody = "<p>The lab uses the Widget daily.</p>", responseCut = False, responseUrl = "https://elsewhere.example/page", responseContentType = "text/html"}
    it "gives the address that answered after redirects, with the text a reader sees there" $
      answeredPage page `shouldBe` Right ("https://elsewhere.example/page", "The lab uses the Widget daily.")
    it "says why a page that was not found or is not text has nothing to read" $ do
      answeredPage page{responseStatus = 404} `shouldBe` Left "the page was not found (404)"
      answeredPage page{responseContentType = "image/png"} `shouldBe` Left "the page is not text (image/png)"

htmlToTextSpec :: Spec
htmlToTextSpec = do
  it "keeps the title and the words a reader sees, and drops script and style" $
    htmlToText "<html><head><title>T</title></head><body><h1>Title</h1><p>Some   words &amp; more</p><script>bad()</script><style>p{}</style>tail</body></html>"
      `shouldBe` "T\nTitle\nSome words & more\ntail"
  it "keeps the title of a page that a script builds" $
    htmlToText "<title>Go workshop - YouTube</title>Loading<div id=\"player\"></div><script>load()</script>"
      `shouldBe` "Go workshop - YouTube\nLoading"
  it "reads a page whose head has no closing tag like one whose head has" $
    map
      htmlToText
      [ "<html><head><title>Docs</title></head><body><p>Install with npm.</p>"
      , "<html><head><title>Docs</title><body><p>Install with npm.</p>"
      , "<html><head><script>load()</script><title>Docs</title><body><p>Install with npm.</p>"
      , "<html><head><title>Docs</title><p>Install with npm.</p>"
      ]
      `shouldBe` replicate 4 "Docs\nInstall with npm."
  it "puts each list item and each table cell on its own line" $
    htmlToText "<ul><li>one</li><li>two</li></ul><table><tr><td>a</td><td>b</td></tr></table>"
      `shouldBe` "one\ntwo\na\nb"
  it "decodes a non-breaking space and collapses it like a space" $
    htmlToText "<p>a&nbsp;b</p>" `shouldBe` "a b"
  it "has no text for a page that holds none" $
    htmlToText "<html><body><script>var x = 1;</script></body></html>" `shouldBe` ""
