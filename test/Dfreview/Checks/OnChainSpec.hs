-- | Tests of reading the update IDs a report cites, and of the check made
-- of what the Scan answers for them.
module Dfreview.Checks.OnChainSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Dfreview.Checks.OnChain (noScan, onChainChecks, updateIds, verdict)
import Dfreview.Checks.TestInput (checking, outcome)
import Dfreview.Types.Check (Check (..), Status (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

update :: Text
update = "1220" <> "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

other :: Text
other = "1220" <> "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"

spec :: Spec
spec = do
  describe "updateIds" updateIdsSpec
  describe "verdict" $ do
    let said cited missing unread = outcome (verdict Map.empty cited missing unread)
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
  describe "onChainChecks" $ do
    let looking scan report answer = checking (`onChainChecks` scan) [report] [] (const answer)
        configured = Just "https://93.184.216.34/api/scan"
    it "passes an update ID the Scan has, fails one it answers 404 for, and leaves unverified one it answers 502 for" $ do
      let looked answer = do
            (checks, paths) <- looking configured ("The update " <> update <> " is on the ledger.") answer
            pure (map checkStatus checks, paths)
          asked = ["/api/scan/v2/updates/" <> update]
      mapM looked [(200, found), (404, Null), (502, Null)]
        `shouldReturn` [([Pass], asked), ([Fail], asked), ([Unverified], asked)]
    it "says how many cited update IDs were not checked when no Scan is configured" $ do
      (checks, _) <- looking Nothing ("The updates " <> update <> " and " <> other <> " are on the ledger.") (200, found)
      map outcome checks
        `shouldBe` [(Unverified, "No Scan is configured to check the 2 update IDs that the delivery report cites.")]
    it "gives no check for a report that cites no update ID, with a Scan or without" $
      mapM (\scan -> looking scan "The release runs on our node." (200, found)) [configured, Nothing]
        `shouldReturn` [([], []), ([], [])]
  where
    -- Scan's answer for an update it has
    found = object ["update_id" .= update, "record_time" .= ("2026-01-04T00:00:00Z" :: Text)]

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
