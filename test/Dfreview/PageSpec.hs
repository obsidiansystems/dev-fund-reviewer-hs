module Dfreview.PageSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Http (Response (..))
import Dfreview.Page (Page (..), answeredPage, htmlToText, oembedAddress, openPage, readPage, videoPage)
import Dfreview.Page.TestPage (textPage)
import Dfreview.Page.VideoSpec (dayOf, descriptionOf, watchPage)
import Dfreview.StandIn (Call (..), asking, webReader)
import Dfreview.TestPdf (pdfOf)
import Test.Hspec

spec :: Spec
spec = do
  describe "htmlToText" htmlToTextSpec
  let page = Response{responseStatus = 200, responseBody = "<p>The lab uses the Widget daily.</p>", responseCut = False, responseUrl = "https://elsewhere.example/page", responseContentType = "text/html"}
  describe "answeredPage" $ do
    it "gives the address that answered after redirects, with the text a reader sees there" $
      answeredPage page `shouldBe` Right (textPage "https://elsewhere.example/page" "The lab uses the Widget daily.")
    it "gives the https addresses that an HTML page links to, each once and without a section, a relative one from the address that answered" $ do
      let links kind = fmap pageLinks (answeredPage page{responseBody = body, responseContentType = kind})
          body =
            "<a href='/changelog'>News</a><A HREF=\"guide?v=2#start\">Guide</A><a href=\" https://team.example/a b \">Demo</a>"
              <> "<a href='https://elsewhere.example/changelog#top'>News again</a><a href='#top'>Top</a><a name='x'>Here</a>"
              <> "<a href='http://plain.example/'>Old</a><a href='mailto:team@acme.example'>Write</a><a href='//%zz'>None</a><link href='/style.css'>"
      links "text/html"
        `shouldBe` Right ["https://elsewhere.example/changelog", "https://elsewhere.example/guide?v=2", "https://team.example/a%20b", "https://elsewhere.example/page"]
      links "text/plain" `shouldBe` Right []
    it "reads XHTML as HTML, and text, JSON, XML and an answer that names no kind as they stand" $ do
      let textOf kind = pageText <$> answeredPage page{responseBody = "<p>Go</p>", responseContentType = kind}
      textOf "application/xhtml+xml" `shouldBe` Right "Go"
      map textOf ["text/plain", "application/json", "application/ld+json", "application/xml", "application/rss+xml", ""]
        `shouldBe` replicate 6 (Right "<p>Go</p>")
    it "says why a page that was not found or is not text has nothing to read" $ do
      answeredPage page{responseStatus = 404} `shouldBe` Left "the page was not found (404)"
      answeredPage page{responseContentType = "image/png"} `shouldBe` Left "the page is not text (image/png)"
  let asked = "/oembed?format=json&url=https://youtu.be/abc"
      told = (200, object ["title" .= ("Go workshop" :: Text), "author_name" .= ("Acme" :: Text)])
      -- a redirect to no address, so the read itself fails
      failing = (302, "/%zz")
      -- the page of a PDF on GitHub, and where GitHub gives the file
      pdfUrl = "https://github.com/acme/widget/blob/main/report.pdf"
      fileAsked = "/acme/widget/raw/main/report.pdf"
  describe "readPage" $ do
    let reading answer watched url = asking (\call -> if callPath call == asked then answer else watched) (\gh -> readPage (webReader gh) url)
        ownPage = String (watchPage [dayOf "Jul 14, 2026", descriptionOf "We build a wallet."])
    it "adds the day and the description from a video's own page to its title and channel, and gives those alone when that page does not answer or holds neither" $ do
      let video text = (Right (textPage "https://youtu.be/abc" text), [asked, "/watch?hl=en&v=abc"])
      reading told (200, ownPage) "https://youtu.be/abc" `shouldReturn` video "Go workshop\nAcme\nJul 14, 2026\nWe build a wallet."
      reading told failing "https://youtu.be/abc" `shouldReturn` video "Go workshop\nAcme"
      reading told (429, "Too many requests") "https://youtu.be/abc" `shouldReturn` video "Go workshop\nAcme"
    it "adds the day and the description also when YouTube does not say what the video is, and its page is opened like any other" $ do
      let answers call
            | callPath call == asked = (401, Null)
            | callPath call == "/abc" = (200, "Go workshop - YouTube")
            | otherwise = (200, ownPage)
      asking answers (\gh -> readPage (webReader gh) "https://youtu.be/abc")
        `shouldReturn` (Right (textPage "https://youtu.be/abc" "Go workshop - YouTube\nJul 14, 2026\nWe build a wallet."), [asked, "/abc", "/watch?hl=en&v=abc"])
    it "asks no more about a video that is not there, nor about any other page" $ do
      reading (404, Null) (200, ownPage) "https://youtu.be/abc" `shouldReturn` (Left "the page was not found (404)", [asked])
      reading told (200, "The guide.") "https://team.example/abc" `shouldReturn` (Right (textPage "https://team.example/abc" "The guide."), ["/abc"])
    it "gives the words of a PDF, for the address of its page on GitHub those of the file" $
      asking (const (200, String (TE.decodeUtf8Lenient (pdfOf [["No open findings."]])))) (\gh -> readPage (webReader gh) pdfUrl)
        `shouldReturn` (Right (textPage ("https://github.com" <> fileAsked) "No open findings."), [fileAsked])
  describe "openPage" $ do
    let opening answer url = asking (\call -> if "/oembed?" `T.isPrefixOf` callPath call then answer else (200, Null)) (\gh -> fmap responseBody <$> openPage (webReader gh) url)
    it "asks YouTube about a video first, opens the page when it does not say or cannot be asked, and opens any other page alone" $ do
      opening told "https://youtu.be/abc" `shouldReturn` (Right "Go workshop\nAcme", [asked])
      opening (401, Null) "https://youtu.be/abc" `shouldReturn` (Right "null", [asked, "/abc"])
      opening failing "https://youtu.be/abc" `shouldReturn` (Right "null", [asked, "/abc"])
      opening told "https://team.example/abc" `shouldReturn` (Right "null", ["/abc"])
    it "asks X for a post first, says when X gives none, and opens the page when X does not say or cannot be asked" $ do
      let postAsked = "/oembed?omit_script=1&url=https://x.com/acme/status/123"
          openingPost answer = opening answer "https://x.com/acme/status/123"
      openingPost (200, object ["html" .= ("<p>Widget 1.2 is out.</p>" :: Text)]) `shouldReturn` (Right "<p>Widget 1.2 is out.</p>", [postAsked])
      openingPost (404, Null) `shouldReturn` (Left "X gave no post for this address (404)", [postAsked])
      openingPost (403, Null) `shouldReturn` (Right "null", [postAsked, "/acme/status/123"])
      openingPost failing `shouldReturn` (Right "null", [postAsked, "/acme/status/123"])
    it "asks Google for the text of a document first, and opens the page when Google gives none" $ do
      let textAsked = "/document/d/1vT0/export?format=txt"
          openingDocument answer = asking (\call -> if callPath call == textAsked then answer else (200, Null)) (\gh -> fmap responseBody <$> openPage (webReader gh) "https://docs.google.com/document/d/1vT0/edit")
      openingDocument (200, "The design.") `shouldReturn` (Right "The design.", [textAsked])
      openingDocument (404, Null) `shouldReturn` (Right "null", [textAsked, "/document/d/1vT0/edit"])
    it "opens the file of a PDF on GitHub and never its page, also when the file is not there or cannot be read" $ do
      let openingPdf answer = asking (const answer) (\gh -> either (const Nothing) (Just . responseStatus) <$> openPage (webReader gh) pdfUrl)
      mapM openingPdf [(200, "A file."), (404, Null), failing] `shouldReturn` [(Just 200, [fileAsked]), (Just 404, [fileAsked]), (Nothing, [fileAsked])]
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
        `shouldBe` Just (Right (textPage "https://youtu.be/abc" "Go & wallet workshop\nAcme"))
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
  it "puts each list item, each table cell and a centered text on its own line" $
    htmlToText "<ul><li>one</li><li>two</li></ul><table><tr><td>a</td><td>b</td></tr></table><center>three</center>four"
      `shouldBe` "one\ntwo\na\nb\nthree\nfour"
  it "decodes a non-breaking space and collapses it like a space" $
    htmlToText "<p>a&nbsp;b</p>" `shouldBe` "a b"
  it "has no text for a page that holds none" $
    htmlToText "<html><body><script>var x = 1;</script></body></html>" `shouldBe` ""
