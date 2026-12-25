-- | What the cost limit of a review leaves to its next pass.
module Dfreview.Agent.BudgetSpec (spec) where

import Dfreview.Agent.Budget (budgetLeft)
import Dfreview.Config (Root (..))
import Dfreview.Config.Limits (Limits (..), ModelLimits (..), loadLimits)
import Dfreview.MonthlyTotalsSpec (costing)
import Dfreview.Types.Artifacts (Spend (..), noSpend)
import Test.Hspec

spec :: Spec
spec = describe "budgetLeft" $
  it "leaves what the passes so far did not use of the review's cost limit, and nothing once they went past it" $ do
    limits <- loadLimits (Root ".")
    let ofTen = limits{limitsModel = (limitsModel limits){modelUsdPerReview = 10}}
    map (budgetLeft ofTen) [noSpend, Spend [costing 4, costing 2.5], Spend [costing 10.5]]
      `shouldBe` [10, 3.5, 0]
