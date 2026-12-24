-- | Tests of reading the update IDs a report cites, and of the check made
-- of what the Scan answers for them.
module Dfreview.Checks.OnChainSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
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
    it "passes when the Scan has every update ID the report cites, one or as many as are looked up" $
      map (\cited -> said cited [] []) [1, 20]
        `shouldBe` [ (Pass, "The configured Scan has the 1 update ID that the delivery report cites.")
                   , (Pass, "The configured Scan has the 20 update IDs that the delivery report cites.")
                   ]
    it "is unverified when the report cites more update IDs than are looked up, and says how many were" $
      said 21 [] [] `shouldBe` (Unverified, "The configured Scan has the first 20 of the 21 update IDs that the delivery report cites, and only these were looked up.")
    it "fails on an update ID the Scan does not have, counted among those looked up unless it is the only one" $
      map (\cited -> said cited [other] []) [1, 2, 35]
        `shouldBe` [ (Fail, "The configured Scan does not have the 1 update ID that the delivery report cites: " <> other <> ".")
                   , (Fail, "The configured Scan does not have 1 of the 2 update IDs that the delivery report cites: " <> other <> ".")
                   , (Fail, "The configured Scan does not have 1 of the first 20 of the 35 update IDs that the delivery report cites: " <> other <> ".")
                   ]
    it "is unverified when the Scan could not be read for an update ID, counted in the same way" $
      map (\cited -> said cited [] [update]) [1, 2, 35]
        `shouldBe` [ (Unverified, "The configured Scan could not be read for the 1 update ID that the delivery report cites.")
                   , (Unverified, "The configured Scan could not be read for 1 of the 2 update IDs that the delivery report cites.")
                   , (Unverified, "The configured Scan could not be read for 1 of the first 20 of the 35 update IDs that the delivery report cites.")
                   ]
    it "fails when the Scan lacks one update ID and could not be read for another" $
      said 2 [other] [update] `shouldBe` (Fail, "The configured Scan does not have 1 of the 2 update IDs that the delivery report cites: " <> other <> ".")
    it "speaks of all those looked up, not of 20 of the 20, when the Scan could not be read for any of them" $
      map (\cited -> snd (said cited [] (replicate 20 update))) [20, 35]
        `shouldBe` [ "The configured Scan could not be read for the 20 update IDs that the delivery report cites."
                   , "The configured Scan could not be read for the first 20 of the 35 update IDs that the delivery report cites."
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
    it "asks the Scan for the first 20 of the update IDs a report cites, and for no more" $ do
      let cited = ["1220" <> T.justifyRight 64 '0' (T.pack (show n)) | n <- [1 .. 21 :: Int]]
      (checks, paths) <- looking configured (T.unwords cited) (200, found)
      map checkStatus checks `shouldBe` [Unverified]
      paths `shouldBe` map ("/api/scan/v2/updates/" <>) (take 20 cited)
    it "says how many cited update IDs were not checked when no Scan is configured" $ do
      (checks, _) <- looking Nothing ("The updates " <> update <> " and " <> other <> " are on the ledger.") (200, found)
      map outcome checks
        `shouldBe` [(Unverified, "No Scan is configured to check the 2 update IDs that the delivery report cites.")]
    it "leaves an update ID unverified when the Scan is at a private address, and reads nothing there" $ do
      (checks, paths) <- looking (Just "https://10.0.0.1/api/scan") update (200, found)
      map checkStatus checks `shouldBe` [Unverified]
      paths `shouldBe` []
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
