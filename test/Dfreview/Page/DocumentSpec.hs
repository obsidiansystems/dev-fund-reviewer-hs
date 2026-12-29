-- | Tests of reading a document on Google Docs and a PDF on the web.
module Dfreview.Page.DocumentSpec (spec) where

import Dfreview.Http (Response (..))
import Dfreview.Page (answeredPage)
import Dfreview.Page.Document (documentAddress, documentPage, pdfAddress, pdfPage)
import Dfreview.Page.TestPage (textPage)
import Dfreview.TestPdf (pdfOf)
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
  describe "pdfAddress" $ do
    it "asks GitHub for the file of a PDF, given the address of its page in any form" $
      map pdfAddress ["https://github.com/acme/widget/blob/main/docs/Audit%20report.pdf", "http://www.GitHub.com/acme/widget/blob/v1.0/REPORT.PDF?raw=true#page=2"]
        `shouldBe` map Just ["https://github.com/acme/widget/raw/main/docs/Audit%20report.pdf", "https://github.com/acme/widget/raw/v1.0/REPORT.PDF"]
    it "asks for none of another file, of a folder or on another site" $
      map pdfAddress ["https://github.com/acme/widget/blob/main/report.pdf.md", "https://github.com/acme/widget/tree/main/report.pdf", "https://team.example/widget/blob/main/report.pdf"]
        `shouldBe` replicate 3 Nothing
  describe "pdfPage" $ do
    let served = Response{responseStatus = 200, responseBody = pdfOf [["No open findings."]], responseCut = False, responseUrl = "https://team.example/report", responseContentType = "application/octet-stream"}
    it "gives the text of a PDF at the address that answered, whatever kind of file the site calls it" $
      (>>= answeredPage) <$> pdfPage served `shouldReturn` Right (textPage "https://team.example/report" "No open findings.")
    it "says why a PDF has no text to read, and leaves any other answer as it is" $ do
      pdfPage served{responseCut = True} `shouldReturn` Left "the PDF is larger than the review reads"
      pdfPage served{responseBody = pdfOf [[]]} `shouldReturn` Left "the PDF holds no text that the review can read, as when its pages are pictures"
      let page = served{responseBody = "<p>The report.</p>", responseCut = True, responseContentType = "text/html"}
      pdfPage page `shouldReturn` Right page
