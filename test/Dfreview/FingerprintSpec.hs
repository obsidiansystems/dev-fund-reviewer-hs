module Dfreview.FingerprintSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Fingerprint
import Dfreview.Types.Milestone (ReportComment (..))
import Test.Hspec

spec :: Spec
spec = do
  describe "normalize" $ do
    it "takes out line endings, invisible characters, trailing spaces and blank runs" $ do
      normalize ("a  \r\n\r\n\r\n\r\nb" <> T.singleton '\x200B' <> "c\r\n") `shouldBe` "a\n\nbc"
      normalize "  x  " `shouldBe` "x"

  describe "reportHash" $ do
    it "is the same for a Windows and a Unix copy of the same text" $
      reportHash 5 "one\r\ntwo\r\n" [report 3 "three\r\n"] `shouldBe` reportHash 5 "one\ntwo\n" [report 3 "three\n"]
    it "ignores the text a delivery comment quotes" $
      reportHash 5 "spec" [report 3 "one\n> quoted words from elsewhere\n"]
        `shouldBe` reportHash 5 "spec" [report 3 "one"]
    it "changes when the delivery comment's own text changes" $
      reportHash 5 "spec" [report 3 "one"] `shouldNotBe` reportHash 5 "spec" [report 3 "one changed"]
    it "does not depend on the order the comments are given in" $
      reportHash 5 "spec" [report 2 "two", report 1 "one"]
        `shouldBe` reportHash 5 "spec" [report 1 "one", report 2 "two"]
    it "changes when the spec text changes" $
      reportHash 5 "spec one" [] `shouldNotBe` reportHash 5 "spec two" []

  describe "lineId" $ do
    it "is six lower-case hex characters of the issue, kind and key" $ do
      lineId 5 "verdict" "D1" `shouldBe` "38fc68"
      let id' = lineId 7 "gate" "G2"
      T.length id' `shouldBe` 6
      T.all (`elem` ("0123456789abcdef" :: String)) id' `shouldBe` True

report :: Int -> Text -> ReportComment
report ident body =
  ReportComment
    { reportId = ident
    , reportAuthor = "alice"
    , reportCreatedAt = UTCTime (fromGregorian 2026 1 1) 0
    , reportEditedAt = Nothing
    , reportUrl = "https://github.com/o/r/issues/5#issuecomment-1"
    , reportBody = body
    }
