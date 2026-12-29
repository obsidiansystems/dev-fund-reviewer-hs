-- | What the cost limit of a review leaves to its next pass, and what a
-- review has spent after one.
module Dfreview.Agent.BudgetSpec (spec) where

import Dfreview.Agent.Budget (budgetLeft, spendAfter)
import Dfreview.Agent.Pass (PassResult (..))
import Dfreview.Config (Root (..))
import Dfreview.Config.Limits (Limits (..), ModelLimits (..), loadLimits)
import Dfreview.MonthlyTotalsSpec (costing)
import Dfreview.Types.Artifacts (PassCost (..), Spend (..), noSpend)
import Test.Hspec

spec :: Spec
spec = do
  describe "budgetLeft" $
    it "leaves what the passes so far did not use of the review's cost limit, and nothing once they went past it" $ do
      limits <- loadLimits (Root ".")
      let ofTen = limits{limitsModel = (limitsModel limits){modelUsdPerReview = 10}}
      map (budgetLeft ofTen) [noSpend, Spend [costing 4, costing 2.5], Spend [costing 10.5]]
        `shouldBe` [10, 3.5, 0]

  describe "spendAfter" $
    it "adds a pass with its name, its cost, its turns and what stopped it, and nothing for a pass that did not run" $ do
      let made = PassResult{resultState = (), resultUsage = mempty, resultCostUsd = 2.5, resultTurns = 3, resultStopped = Just "cost limit", resultToolLimit = False}
          spent = Spend [costing 4]
      spendAfter "runs" (Just made) spent
        `shouldBe` Spend [costing 4, PassCost{passCostName = "runs", passCostUsd = 2.5, passCostTurns = 3, passCostStopped = Just "cost limit"}]
      spendAfter "runs" (Nothing :: Maybe (PassResult ())) spent `shouldBe` spent
