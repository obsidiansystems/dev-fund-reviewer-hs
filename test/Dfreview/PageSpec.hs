module Dfreview.PageSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Text (Text)
import Dfreview.Http (Response (..))
import Dfreview.Page (answeredPage, htmlToText, oembedAddress, openPage, videoPage)
import Dfreview.StandIn (Call (..), asking, webReader)
import Test.Hspec

spec :: Spec
spec = do
  describe "htmlToText" htmlToTextSpec
  let page = Response{responseStatus = 200, responseBody = "<p>The lab uses the Widget daily.</p>", responseCut = False, responseUrl = "https://elsewhere.example/page", responseContentType = "text/html"}
  describe "answeredPage" $ do
    it "gives the address that answered after redirects, with the text a reader sees there" $
      answeredPage page `shouldBe` Right ("https://elsewhere.example/page", "The lab uses the Widget daily.")
    it "says why a page that was not found or is not text has nothing to read" $ do
      answeredPage page{responseStatus = 404} `shouldBe` Left "the page was not found (404)"
      answeredPage page{responseContentType = "image/png"} `shouldBe` Left "the page is not text (image/png)"
  describe "openPage" $
    it "asks YouTube about a video first, opens the page when it does not say or cannot be asked, and opens any other page alone" $ do
      let opening answer url = asking (\call -> if callPath call == asked then answer else (200, Null)) (\gh -> fmap responseBody <$> openPage (webReader gh) url)
          asked = "/oembed?format=json&url=https://youtu.be/abc"
          told = (200, object ["title" .= ("Go workshop" :: Text), "author_name" .= ("Acme" :: Text)])
      opening told "https://youtu.be/abc" `shouldReturn` (Right "Go workshop\nAcme", [asked])
      opening (401, Null) "https://youtu.be/abc" `shouldReturn` (Right "null", [asked, "/abc"])
      -- a redirect to no address, so the read itself fails
      opening (302, "/%zz") "https://youtu.be/abc" `shouldReturn` (Right "null", [asked, "/abc"])
      opening told "https://team.example/abc" `shouldReturn` (Right "null", ["/abc"])
  describe "oembedAddress" $
    it "asks about a video on YouTube by its ID alone, and about no channel, playlist, embedded video or other site" $ do
      map
        oembedAddress
        [ "https://www.youtube.com/watch?v=abc&t=60"
        , "https://m.youtube.com/watch?list=PL1&v=abc"
        , "https://youtube.com/live/abc?feature=share"
        , "https://youtube.com/shorts/abc"
        , "http://youtu.be/abc/"
        ]
        `shouldBe` replicate 5 (Just "https://www.youtube.com/oembed?format=json&url=https://youtu.be/abc")
      oembedAddress "https://youtu.be/abcdefghi-_x" `shouldBe` Just "https://www.youtube.com/oembed?format=json&url=https://youtu.be/abcdefghi-_"
      map oembedAddress ["https://www.youtube.com/@acme", "https://www.youtube.com/playlist?list=PL1", "https://www.youtube.com/embed/abc", "https://team.example/watch?v=abc"]
        `shouldBe` replicate 4 Nothing
  describe "videoPage" $
    it "gives a video's title and channel at its own address, and tells a video that is not there from an answer that does not say" $ do
      let said status body = answeredPage <$> videoPage "https://youtu.be/abc" page{responseStatus = status, responseBody = body}
      said 200 "{\"title\": \"Go \\u0026 wallet workshop\", \"author_name\": \"Acme\", \"type\": \"video\"}"
        `shouldBe` Just (Right ("https://youtu.be/abc", "Go & wallet workshop\nAcme"))
      map (`said` "") [400, 404] `shouldBe` replicate 2 (Just (Left "the page was not found (404)"))
      map (`said` "") [200, 401, 403, 500] `shouldBe` replicate 4 Nothing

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
