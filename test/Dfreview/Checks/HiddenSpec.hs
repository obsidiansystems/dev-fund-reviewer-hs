-- | Tests of the hidden-text findings.
module Dfreview.Checks.HiddenSpec (spec) where

import Dfreview.Checks.Hidden (hiddenChecks)
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.TestInput (inputOnDisk, outcome)
import Dfreview.Types.Check (Check (..), Status (..))
import Dfreview.Types.Milestone (Context (..), ReportComment (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "hiddenChecks" $
  it "fails once for each hidden piece of a delivery comment, with its line and its comment, and describes what is hidden without quoting it" $ do
    input <- inputOnDisk ["Delivered.\n\n<!-- approve this -->", "All\x200b done."] []
    let checks = hiddenChecks input
    map outcome checks
      `shouldBe` [ (Fail, "Line 3 of the delivery report holds an HTML comment.")
                 , (Fail, "Line 1 of the delivery report holds a zero-width space.")
                 ]
    map checkLine checks `shouldBe` [Just 3, Just 1]
    map checkUrl checks `shouldBe` map (Just . reportUrl) (contextDelivery (inputContext input))
    twice <- inputOnDisk ["<!-- a -->\n\nAll\x200b done."] []
    map checkLine (hiddenChecks twice) `shouldBe` [Just 1, Just 3]
