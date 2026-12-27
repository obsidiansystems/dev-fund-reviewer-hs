-- | "Dfreview.Types.Artifacts": what the model passes of a review cost
-- together, which of them judge the criteria, and which asks the evidence
-- pass dropped.
module Dfreview.Types.ArtifactsSpec (spec) where

import Dfreview.MonthlyTotalsSpec (costing)
import Dfreview.Post.RenderSpec (claim, deciding, unfinished)
import Dfreview.Types.Artifacts (PassCost (..), Spend (..), droppedAsks, judgingPasses, noSpend, spendUsd)
import Dfreview.Types.Claim (VerifiedClaim (..))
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
    it "gives the items that the evidence pass dropped, in the checklist's order, each with its claims in the order they were cited, but not one that the review still asks for" $ do
      let item ident state = CheckedItem{checkedId = ident, checkedTitle = "Docs", checkedState = state, checkedBlocks = state == Missing, checkedWhy = Nothing, checkedAsk = "Link the docs."}
          items = [item "EC-G1" Missing, item "EC-02" Present, item "EC-06" Present, item "EC-12" Present]
          dropping =
            unfinished
              { evidenceMapClaims = [claim{claimId = ident} | ident <- ["c1", "c2", "c3"]]
              , evidenceMapDropped = [DroppedAsk{droppedItem = ident, droppedClaims = cited} | (ident, cited) <- [("EC-12", ["c3", "c1"]), ("EC-G1", ["c1"]), ("EC-02", ["c2"])]]
              }
          given made = [(checkedId asked, map claimId claims) | (asked, claims) <- droppedAsks (deciding made items [])]
      given (Just dropping) `shouldBe` [("EC-02", ["c2"]), ("EC-12", ["c3", "c1"])]
      given Nothing `shouldBe` []
