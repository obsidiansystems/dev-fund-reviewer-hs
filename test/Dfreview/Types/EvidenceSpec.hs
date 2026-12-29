-- | "Dfreview.Types.Evidence": which criteria need evidence of their own,
-- which missing items the evidence check asks for without stopping the
-- review, which items code could not decide, which claims of the evidence
-- pass a list of ids names, and the evidence map and the dropped asks of an
-- older run.
module Dfreview.Types.EvidenceSpec (spec) where

import Data.Aeson (decode, encode)
import Data.Text (Text)
import Dfreview.Post.RenderSpec (claim, unfinished)
import Dfreview.Types.Claim (VerifiedClaim (..))
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), CriterionState (..), DroppedAsk (..), EvidenceMap (..), ItemState (..), alsoAskedItems, claimsNamed, needsEvidence, undecidedItems)
import Test.Hspec

spec :: Spec
spec = do
  describe "needsEvidence" $
    it "says that a criterion asks for evidence of its own, but not one that only says how the Fund decides or only asks for the deliverables" $
      filter (not . needsEvidence) [minBound ..] `shouldBe` [Process, Restated]
  describe "alsoAskedItems" $
    it "gives the missing items that do not stop the review, in the checklist's order, and neither a missing one that stops it nor one in another state" $
      map checkedId (alsoAskedItems (completeness [("EC-G2", Missing, True), ("EC-02", Missing, False), ("EC-06", Present, False), ("EC-07", NotDecided, False), ("EC-08", CantVerify, False), ("EC-12", NotApplicable, False), ("EC-14", Missing, False)]))
        `shouldBe` ["EC-02", "EC-14"]
  describe "undecidedItems" $
    it "gives the items that could stop the review and that code could not decide, in the checklist's order, but not EC-G2" $
      map checkedId (undecidedItems (completeness [("EC-G1", NotDecided, True), ("EC-G2", NotDecided, True), ("EC-02", NotDecided, False), ("EC-08", Missing, True), ("EC-16", NotDecided, True)]))
        `shouldBe` ["EC-G1", "EC-16"]

  describe "claimsNamed" $
    it "gives the claims in the order of the ids, and none for an id that the evidence pass has no claim for" $ do
      let made = unfinished{evidenceMapClaims = [claim{claimId = ident} | ident <- ["c1", "c2"]]}
      map claimId (claimsNamed made ["c2", "c3", "c1"]) `shouldBe` ["c2", "c1"]

  describe "DroppedAsk" $
    it "reads back the reason that it was written with, and an empty one where an older build wrote none" $ do
      let dropped = DroppedAsk{droppedItem = "EC-12", droppedReason = "The README is the docs entry point.", droppedClaims = ["abc123"]}
      decode (encode dropped) `shouldBe` Just dropped
      decode "{\"item\":\"EC-12\",\"claims\":[\"abc123\"]}" `shouldBe` Just dropped{droppedReason = ""}

  describe "EvidenceMap" $
    it "reads a map that an older build wrote, which holds no dropped asks, as one with none" $
      decode "{\"finished\":true,\"mappings\":[],\"claims\":[]}"
        `shouldBe` Just EvidenceMap{evidenceMapFinished = True, evidenceMapMappings = [], evidenceMapClaims = [], evidenceMapDropped = []}

-- | The result of an evidence check with these items, each with its state
-- and whether a miss of it stops the review.
completeness :: [(Text, ItemState, Bool)] -> Completeness
completeness items =
  Completeness
    { completenessNoReport = False
    , completenessItems = [CheckedItem ident "Release link" state blocks Nothing "Add a link to the release." | (ident, state, blocks) <- items]
    , completenessCriteria = []
    , completenessChecklist = "1"
    }
