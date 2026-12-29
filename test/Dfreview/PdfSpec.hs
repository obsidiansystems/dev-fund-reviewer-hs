-- | Tests of reading a PDF: the words of its pages, and why one gives none.
module Dfreview.PdfSpec (spec) where

import Data.ByteString.Char8 qualified as BC
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Pdf (PdfLimits (..), isPdf, isPdfPath, pdfLimits, pdfText)
import Dfreview.TestPdf (circularPdf, emptyPasswordPdf, lockedPdf, packedPdf, pdfOf)
import Test.Hspec

spec :: Spec
spec = do
  let twoPages = pdfOf [["First"], ["Second"]]
  describe "isPdf" $
    it "knows a PDF by its first bytes alone" $
      map isPdf [twoPages, "PDF", "How a file starts: %PDF-1.7"] `shouldBe` [True, False, False]

  describe "isPdfPath" $
    it "knows the path of a PDF by its ending, in any case" $
      map isPdfPath ["docs/report.pdf", "Report.PDF", "report.pdf.md", "pdf"] `shouldBe` [True, True, False, False]

  describe "pdfText" $ do
    let damaged = Left "the PDF is damaged, or written in a way that the review cannot read"
    it "gives the words of each page in turn, without blank lines and with one space for several" $
      pdfText pdfLimits (pdfOf [["Audit  report", " ", "No open   findings."], [], ["Appendix"]])
        `shouldReturn` Right "Audit report\nNo open findings.\nAppendix"

    it "follows the page tree in its order, and reads each part once when one leads back to the root" $
      pdfText pdfLimits circularPdf `shouldReturn` Right "First\nSecond"

    it "opens a PDF whose password is empty, and says of any other password that the PDF asks for it" $ do
      pdfText pdfLimits emptyPasswordPdf `shouldReturn` Right "Approved"
      pdfText pdfLimits lockedPdf `shouldReturn` Left "the PDF asks for a password"

    it "says that pages without text may be pictures" $
      pdfText pdfLimits (pdfOf [[], []]) `shouldReturn` Left "the PDF holds no text that the review can read, as when its pages are pictures"

    it "refuses a PDF that is cut short, and all of one that lacks a page" $ do
      pdfText pdfLimits (BC.take 400 twoPages) `shouldReturn` damaged
      let lacking = TE.encodeUtf8 (T.replace "6 0 R" "9 0 R" (TE.decodeUtf8Lenient twoPages))
      pdfText pdfLimits lacking `shouldReturn` damaged

    it "reads a page whose content is packed, and refuses a small PDF whose page unpacks to more than the limit of memory" $ do
      pdfText pdfLimits (packedPdf ["No open findings."]) `shouldReturn` Right "No open findings."
      let large = packedPdf [BC.replicate 50_000_000 ' ']
      -- the length also builds the file here, so that only its reading is counted
      BC.length large `shouldSatisfy` (< 100_000)
      pdfText pdfLimits{pdfMemory = 10_000_000} large `shouldReturn` Left "reading the PDF takes more memory than the review gives it"

    it "reads up to the limit of characters, and says which limit ends the reading" $ do
      pdfText pdfLimits{pdfCharacters = 11} twoPages `shouldReturn` Right "First\nSecond"
      pdfText pdfLimits{pdfCharacters = 10} twoPages `shouldReturn` Left "the PDF holds more text than the review reads"
      pdfText pdfLimits{pdfSeconds = 0} twoPages `shouldReturn` Left "the PDF could not be read within 0 seconds"
      pdfText pdfLimits{pdfMemory = 0} twoPages `shouldReturn` Left "reading the PDF takes more memory than the review gives it"
