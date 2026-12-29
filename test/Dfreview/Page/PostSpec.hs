-- | Tests of reading a post on X.
module Dfreview.Page.PostSpec (spec) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Dfreview.Http (Response (..))
import Dfreview.Page (Page (..), answeredPage)
import Dfreview.Page.Post (postAddress, postPage)
import Dfreview.Page.TestPage (textPage)
import Test.Hspec

spec :: Spec
spec = do
  describe "postAddress" $ do
    it "asks for a post by its account's name and its ID alone, at each host of X" $
      map
        postAddress
        [ "https://x.com/acme_1/status/123?s=20"
        , "http://www.X.com/acme_1/status/123/photo/1"
        , "https://mobile.x.com/acme_1/status/123/"
        , "https://twitter.com/acme_1/status/123#m"
        , "https://mobile.twitter.com/acme_1/status/123"
        ]
        `shouldBe` replicate 5 (Just "https://publish.x.com/oembed?omit_script=1&url=https://x.com/acme_1/status/123")
    it "asks for none on another page of X or on another site, nor where the address is none or holds more than a name and an ID" $
      map
        postAddress
        [ "https://x.com/acme_1"
        , "https://x.com/acme_1/article/123"
        , "https://team.example/acme_1/status/123"
        , "https://x.com/acme 1/status/123"
        , "https://x.com/acm\233/status/123"
        , "https://x.com/acme_1&lang=uk/status/123"
        , "https://x.com/acme_1/status/123&lang=uk"
        ]
        `shouldBe` replicate 7 Nothing
  describe "postPage" $ do
    it "gives the words of a post, its author and its day at the post's own address, and of a post without words the last two" $ do
      let shown body = (>>= answeredPage) <$> said 200 body
          seen text = Just (Right (textPage "https://x.com/acme_1/status/123" text){pageLinks = ["https://x.com/acme_1/status/123"]})
          author = "&mdash; Acme (@acme_1) <a href=\\\"https://x.com/acme_1/status/123\\\">July 14, 2026</a></blockquote>\\n"
      shown ("{\"html\": \"<blockquote><p>Widget 1.2 is out &amp; free.<br>https://t.co/a1</p>" <> author <> "\"}")
        `shouldBe` seen "Widget 1.2 is out & free.\nhttps://t.co/a1\n\8212 Acme (@acme_1) July 14, 2026"
      shown ("{\"html\": \"<blockquote><p></p>" <> author <> "\"}")
        `shouldBe` seen "\8212 Acme (@acme_1) July 14, 2026"
    it "says that X gave no post, and gives nothing for an answer that does not say" $ do
      said 404 "" `shouldBe` Just (Left "X gave no post for this address (404)")
      map (`said` "") [200, 403, 429, 500] `shouldBe` replicate 4 Nothing
      said 200 "{\"error\": \"Try again later\"}" `shouldBe` Nothing

-- | The page of a post when X answers with this status and this body.
said :: Int -> ByteString -> Maybe (Either Text Response)
said status body =
  postPage
    "https://x.com/acme_1/status/123"
    Response{responseStatus = status, responseBody = body, responseCut = False, responseUrl = "https://publish.x.com/oembed", responseContentType = "application/json"}
