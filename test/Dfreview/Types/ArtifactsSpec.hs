-- | "Dfreview.Types.Artifacts": what the model passes of a review cost
-- together, and which of them judge the criteria.
module Dfreview.Types.ArtifactsSpec (spec) where

import Dfreview.MonthlyTotalsSpec (costing)
import Dfreview.Types.Artifacts (PassCost (..), Spend (..), judgingPasses, noSpend, spendUsd)
import Test.Hspec

spec :: Spec
spec = do
  describe "spendUsd" $
    it "adds up what the passes cost, also one that a limit ended, and gives 0 when there was none" $
      map spendUsd [Spend [costing 0.5, (costing 0.25){passCostStopped = Just "cost limit"}], noSpend]
        `shouldBe` [0.75, 0]

  describe "judgingPasses" $
    it "gives every pass but the evidence pass, in the order they ran" $
      map passCostName (judgingPasses (Spend [(costing 0.5){passCostName = name} | name <- ["evidence", "investigate", "runs", "refute"]]))
        `shouldBe` ["investigate", "runs", "refute"]
