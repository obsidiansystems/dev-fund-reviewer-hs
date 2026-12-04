-- | Tests of the hidden-text findings.
module Dfreview.Checks.HiddenSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Dfreview.Checks.Hidden (hiddenFindings)
import Dfreview.Markdown (Hidden (..))
import Dfreview.Types.Check (Check (..), Status (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldContain)

spec :: Spec
spec = describe "hiddenFindings" $ do
  let checks =
        hiddenFindings
          Map.empty
          [ Hidden 3 "an HTML comment"
          , Hidden 5 "a zero-width character"
          ]
  it "fails once for each hidden piece" $
    map checkStatus checks `shouldBe` [Fail, Fail]
  it "names the line of the delivery report" $
    map checkLine checks `shouldBe` [Just 3, Just 5]
  it "describes what is hidden without quoting it" $ do
    map (T.unpack . checkDetail) checks
      `shouldContain` ["Line 5 of the delivery report holds a zero-width character."]
