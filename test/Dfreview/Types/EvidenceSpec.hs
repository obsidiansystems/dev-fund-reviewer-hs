-- | "Dfreview.Types.Evidence": which criteria need evidence of their own,
-- and which missing items the evidence check asks for without stopping the
-- review.
module Dfreview.Types.EvidenceSpec (spec) where

import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), CriterionState (..), ItemState (..), alsoAskedItems, needsEvidence)
import Test.Hspec

spec :: Spec
spec = do
  describe "needsEvidence" $
    it "says that a criterion asks for evidence of its own, but not one that only says how the Fund decides or only asks for the deliverables" $
      filter (not . needsEvidence) [minBound ..] `shouldBe` [Process, Restated]
  describe "alsoAskedItems" $
    it "gives the missing items that do not stop the review, in the checklist's order, and neither a missing one that stops it nor one in another state" $ do
      let items = [CheckedItem ident "Release link" state blocks Nothing "Add a link to the release." | (ident, state, blocks) <- [("EC-G2", Missing, True), ("EC-02", Missing, False), ("EC-06", Present, False), ("EC-07", NotDecided, False), ("EC-08", CantVerify, False), ("EC-12", NotApplicable, False), ("EC-14", Missing, False)]]
      map checkedId (alsoAskedItems Completeness{completenessNoReport = False, completenessItems = items, completenessCriteria = [], completenessChecklist = "1"})
        `shouldBe` ["EC-02", "EC-14"]
