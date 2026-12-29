-- | "Dfreview.Types.Artifacts": what the model passes of a review cost
-- together, which of them judge the criteria, and which asks the evidence
-- pass dropped.
module Dfreview.Types.ArtifactsSpec (spec) where

import Dfreview.MonthlyTotalsSpec (costing)
import Dfreview.Post.RenderSpec (deciding, unfinished)
import Dfreview.Types.Artifacts (PassCost (..), Spend (..), droppedAsks, judgingPasses, noSpend, spendUsd)
import Dfreview.Types.Evidence (CheckedItem (..), DroppedAsk (..), EvidenceMap (..), ItemState (..))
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

  describe "droppedAsks" $
    it "gives the items that the evidence pass dropped, in the checklist's order, each with its reason and claims, but not one that the review still asks for" $ do
      let item ident state = CheckedItem{checkedId = ident, checkedTitle = "Docs", checkedState = state, checkedBlocks = state == Missing, checkedWhy = Nothing, checkedAsk = "Link the docs."}
          items = [item "EC-G1" Missing, item "EC-02" Present, item "EC-06" Present, item "EC-12" Present]
          dropped ident = DroppedAsk{droppedItem = ident, droppedReason = "The README gives " <> ident <> ".", droppedClaims = ["c1"]}
          given made = [(checkedId asked, ask) | (asked, ask) <- droppedAsks (deciding made items [])]
      given (Just unfinished{evidenceMapDropped = map dropped ["EC-12", "EC-G1", "EC-02"]}) `shouldBe` [(ident, dropped ident) | ident <- ["EC-02", "EC-12"]]
      given Nothing `shouldBe` []
