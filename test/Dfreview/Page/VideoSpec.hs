-- | Tests of what a video's own page on YouTube gives.
module Dfreview.Page.VideoSpec (spec, watchPage, dayOf, descriptionOf) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Page.Video (videoDetails)
import Test.Hspec

spec :: Spec
spec =
  describe "videoDetails" $ do
    it "gives the day and the description of a video, and not how often it was watched" $
      videoDetails
        ( watchPage
            [ dayOf "Streamed live on Jul 14, 2026"
            , descriptionOf "Nodes \\u0026 wallets.\\nSlides: https://acme.example/slides"
            , "{\"itemSectionRenderer\": {}}"
            ]
        )
        `shouldBe` ["Streamed live on Jul 14, 2026", "Nodes & wallets.\nSlides: https://acme.example/slides"]
    it "gives the one of the two that the page holds, and nothing when it holds neither" $ do
      videoDetails (watchPage [dayOf "Jul 14, 2026"]) `shouldBe` ["Jul 14, 2026"]
      videoDetails (watchPage [descriptionOf "A workshop."]) `shouldBe` ["A workshop."]
      videoDetails (watchPage []) `shouldBe` []
    it "leaves out a day that is told by the time since then" $
      videoDetails (watchPage [dayOf "Streamed live 2 hours ago", descriptionOf "A workshop."]) `shouldBe` ["A workshop."]
    it "gives a description of thousands of words whole" $ do
      let long = T.replicate 5000 "word "
      videoDetails (watchPage [descriptionOf long]) `shouldBe` [long]
    it "gives nothing of an empty page, of one that asks about cookies, nor of one whose data has another form or is cut" $
      map
        videoDetails
        [ ""
        , "<h1>Before you continue to YouTube</h1><form><button>Accept all</button></form>"
        , "<script>var ytInitialData = {\"contents\": {\"singleColumnWatchNextResults\": {}}};</script>"
        , "<script>var ytInitialData = {\"contents\":"
        ]
        `shouldBe` replicate 4 []

-- | The page of a video that holds these parts below the video, as JSON.
watchPage :: [Text] -> Text
watchPage parts =
  "<title>Go workshop - YouTube</title><script>load()</script>"
    <> "<script nonce=\"a\">var ytInitialData = {\"contents\": {\"twoColumnWatchNextResults\": {\"results\": {\"results\": {\"contents\": ["
    <> T.intercalate ", " parts
    <> "]}}}}};</script><p>About</p>"

-- | The part with the day of a video, which also counts its views.
dayOf :: Text -> Text
dayOf day = "{\"videoPrimaryInfoRenderer\": {\"viewCount\": {\"simpleText\": \"1,204 views\"}, \"dateText\": {\"simpleText\": \"" <> day <> "\"}}}"

-- | The part with the description of a video.
descriptionOf :: Text -> Text
descriptionOf text = "{\"videoSecondaryInfoRenderer\": {\"attributedDescription\": {\"content\": \"" <> text <> "\"}}}"
