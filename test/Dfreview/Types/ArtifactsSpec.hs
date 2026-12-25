-- | "Dfreview.Types.Artifacts": what the model passes of a review cost
-- together.
module Dfreview.Types.ArtifactsSpec (spec) where

import Dfreview.MonthlyTotalsSpec (costing)
import Dfreview.Types.Artifacts (PassCost (..), Spend (..), noSpend, spendUsd)
import Test.Hspec

spec :: Spec
spec =
  describe "spendUsd" $
    it "adds up what the passes cost, also one that a limit ended, and gives 0 when there was none" $
      map spendUsd [Spend [costing 0.5, (costing 0.25){passCostStopped = Just "cost limit"}], noSpend]
        `shouldBe` [0.75, 0]
