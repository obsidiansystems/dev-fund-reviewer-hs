-- | Tests of reading a document on Google Docs.
module Dfreview.Page.DocumentSpec (spec) where

import Dfreview.Http (Response (..))
import Dfreview.Page (answeredPage)
import Dfreview.Page.Document (documentAddress, documentPage)
import Dfreview.Page.TestPage (textPage)
import Test.Hspec

spec :: Spec
spec = do
  describe "documentAddress" $ do
    it "asks for the text of a document from each of its pages, by the document's ID alone" $
      map
        documentAddress
        [ "https://docs.google.com/document/d/1vT0-F_x/edit?tab=t.0#heading=h.1"
        , "https://docs.google.com/document/d/1vT0-F_x"
        , "http://docs.google.com/document/u/0/d/1vT0-F_x/preview"
        ]
        `shouldBe` replicate 3 (Just "https://docs.google.com/document/d/1vT0-F_x/export?format=txt")
    it "asks for none of a document published to the web, of a sheet or on another site" $
      map
        documentAddress
        [ "https://docs.google.com/document/d/e/2PACX-1vT0/pub"
        , "https://docs.google.com/spreadsheets/d/1vT0-F_x/edit"
        , "https://team.example/document/d/1vT0-F_x/edit"
        ]
        `shouldBe` replicate 3 Nothing
  describe "documentPage" $
    it "gives the text at the document's own address, and nothing for a web page or an error" $ do
      let url = "https://docs.google.com/document/d/1vT0-F_x/edit"
          told = Response{responseStatus = 200, responseBody = "The design.", responseCut = False, responseUrl = "https://doc-0o.googleusercontent.com/export/a1", responseContentType = "text/plain; charset=utf-8"}
      (answeredPage <$> documentPage url told) `shouldBe` Just (Right (textPage url "The design."))
      map (documentPage url) [told{responseContentType = "text/html; charset=utf-8"}, told{responseStatus = 401}] `shouldBe` [Nothing, Nothing]
