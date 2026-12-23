-- | Tests of reading the update IDs a report cites, and of the check made
-- of what the Scan answers for them.
module Dfreview.Checks.OnChainSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Dfreview.Checks.OnChain (noScan, updateIds, verdict)
import Dfreview.Types.Check (Check (..), Status (..))
import Test.Hspec (Spec, describe, it, shouldBe)

update :: Text
update = "1220" <> "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

other :: Text
other = "1220" <> "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"

spec :: Spec
spec = do
  describe "updateIds" updateIdsSpec
  describe "verdict" $ do
    let said cited missing unread = let c = verdict Map.empty cited missing unread in (checkStatus c, checkDetail c)
    it "passes when the Scan has every update ID the report cites" $
      said 20 [] [] `shouldBe` (Pass, "The configured Scan has the 20 update IDs that the delivery report cites.")
    it "is unverified when the report cites more update IDs than are looked up, and says how many were" $
      said 21 [] [] `shouldBe` (Unverified, "The configured Scan has the first 20 of the 21 update IDs that the delivery report cites, and only these were looked up.")
    it "fails on an update ID the Scan does not have, counted among those looked up" $
      map (\cited -> said cited [other] [update]) [2, 35]
        `shouldBe` [ (Fail, "The configured Scan does not have 1 of the 2 update IDs that the delivery report cites: " <> other <> ".")
                   , (Fail, "The configured Scan does not have 1 of the first 20 of the 35 update IDs that the delivery report cites: " <> other <> ".")
                   ]
    it "is unverified when the Scan could not be read for an update ID, counted among those looked up" $
      map (\cited -> said cited [] [update]) [2, 35]
        `shouldBe` [ (Unverified, "1 of the 2 update IDs that the delivery report cites could not be read from the configured Scan.")
                   , (Unverified, "1 of the first 20 of the 35 update IDs that the delivery report cites could not be read from the configured Scan.")
                   ]
  describe "noScan" $
    it "says how many update IDs the report cites, and one in the singular" $
      map (checkDetail . noScan Map.empty) [2, 1]
        `shouldBe` ["No Scan is configured to check the 2 update IDs that the delivery report cites.", "No Scan is configured to check the 1 update ID that the delivery report cites."]

updateIdsSpec :: Spec
updateIdsSpec = do
  it "reads an update ID" $
    updateIds ("The update " <> update <> " is on the Scan.")
      `shouldBe` [update]
  it "does not read the update part of a party ID" $
    updateIds ("Party Alice::" <> update <> " signed it.") `shouldBe` []
  it "reads a real update even when a party ID is near" $
    updateIds ("Alice::" <> other <> " sent " <> update <> ".") `shouldBe` [update]
  it "finds each update once" $
    updateIds (update <> " and " <> update) `shouldBe` [update]
