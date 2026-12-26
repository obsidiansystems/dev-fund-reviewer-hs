-- | The pieces that the readers of the runners' reports share.
module Dfreview.Sandbox.Output.Reports.CommonSpec (spec) where

import Data.Text qualified as T
import Dfreview.Regex (capture, regex)
import Dfreview.Sandbox.Output.Reports.Common (Report (..), namedParts, ofOne, parts, startsWith)
import Test.Hspec

spec :: Spec
spec = do
  describe "ofOne" $
    it "reports one failed test" $
      ofOne "submits" ["refused"] `shouldBe` Report{reportTests = 1, reportName = Just "submits", reportLines = ["refused"]}

  describe "parts" $
    it "cuts a part at each line that starts one, and leaves out the lines before the first" $
      parts ("FAIL" `T.isPrefixOf`) ["setup", "FAIL a", "refused", "", "FAIL b"]
        `shouldBe` [("FAIL a", ["refused", ""]), ("FAIL b", [])]

  describe "namedParts" $
    it "cuts a part at each line in which the pattern's group finds a name, and gives the name in the line's place" $
      namedParts (capture (regex "^FAIL (.*)$")) ["setup", "FAIL a", "refused", "", "FAIL b"]
        `shouldBe` [("a", ["refused", ""]), ("b", [])]

  describe "startsWith" $
    it "finds the words behind a line's indent, and not later in the line" $ do
      startsWith "error:" "      error: 'refused'" `shouldBe` True
      startsWith "error:" "an error: 'refused'" `shouldBe` False
