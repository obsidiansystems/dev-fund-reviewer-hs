-- | Tests of reading the update IDs a report cites, and of the check made
-- of what the Scan answers for them.
module Dfreview.Checks.OnChainSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.OnChain (Outcome (..), noScan, onChainChecks, updateIds, verdict)
import Dfreview.Checks.TestInput (checking, outcome)
import Dfreview.StandIn (Call (..))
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
    let said cited = outcome . verdict Map.empty cited
        present count = replicate count (update, Present)
    it "passes when the Scan has every update ID the report cites, one or as many as are looked up" $
      map (\cited -> said cited (present cited)) [1, 20]
        `shouldBe` [ (Pass, "The configured Scan has the 1 update ID that the delivery report cites.")
                   , (Pass, "The configured Scan has the 20 update IDs that the delivery report cites.")
                   ]
    it "is unverified when the report cites more update IDs than are looked up, and says how many were" $
      said 21 (present 20) `shouldBe` (Unverified, "The configured Scan has the first 20 of the 21 update IDs that the delivery report cites, and only these were looked up.")
    it "is unverified for an update ID the Scan does not have, counted among those looked up unless it is the only one" $
      map (\cited -> said cited ((other, Missing) : present (min 20 cited - 1))) [1, 2, 35]
        `shouldBe` [ (Unverified, "The configured Scan does not have the 1 update ID that the delivery report cites, which may be of another network or older than its records: " <> T.take 12 other <> ".")
                   , (Unverified, "The configured Scan does not have 1 of the 2 update IDs that the delivery report cites, which may be of another network or older than its records: " <> T.take 12 other <> ".")
                   , (Unverified, "The configured Scan does not have 1 of the first 20 of the 35 update IDs that the delivery report cites, which may be of another network or older than its records: " <> T.take 12 other <> ".")
                   ]
    it "is unverified when the Scan could not be read for an update ID, counted in the same way" $
      map (\cited -> said cited ((other, Unread) : present (min 20 cited - 1))) [1, 2, 35]
        `shouldBe` [ (Unverified, "The configured Scan could not be read for the 1 update ID that the delivery report cites.")
                   , (Unverified, "The configured Scan could not be read for 1 of the 2 update IDs that the delivery report cites.")
                   , (Unverified, "The configured Scan could not be read for 1 of the first 20 of the 35 update IDs that the delivery report cites.")
                   ]
    it "speaks of all those looked up, not of 20 of the 20, when the Scan could not be read for any of them" $
      map (\cited -> snd (said cited (replicate 20 (update, Unread)))) [20, 35]
        `shouldBe` [ "The configured Scan could not be read for the 20 update IDs that the delivery report cites."
                   , "The configured Scan could not be read for the first 20 of the 35 update IDs that the delivery report cites."
                   ]
    it "fails for a transaction that the network rejected, whatever the Scan says of the other update IDs, and names each one" $ do
      map (\others -> said 2 ((other, Rejected) : [(update, found) | found <- others])) [[Present], [Missing], [Unread]]
        `shouldBe` replicate 3 (Fail, "The configured Scan shows a rejected transaction for 1 of the 2 update IDs that the delivery report cites: " <> T.take 12 other <> ".")
      snd (said 2 [(update, Rejected), (other, Rejected)])
        `shouldBe` "The configured Scan shows a rejected transaction for the 2 update IDs that the delivery report cites: " <> T.take 12 update <> ", " <> T.take 12 other <> "."
    it "names the update ID the Scan does not have when it could not be read for another" $
      snd (said 2 [(update, Unread), (other, Missing)])
        `shouldBe` "The configured Scan does not have 1 of the 2 update IDs that the delivery report cites, which may be of another network or older than its records: " <> T.take 12 other <> "."
    it "is unverified, whatever it says of the others, when one answer is none that a Scan gives" $
      map (\others -> said 2 ((other, NotScan) : [(update, found) | found <- others])) [[Present], [Rejected], [Missing], [Unread]]
        `shouldBe` replicate 4 notAScan
    it "speaks of all that the report cites, not of those looked up, when one answer is none that a Scan gives" $
      snd (said 35 ((other, NotScan) : present 19))
        `shouldBe` "The address configured for the Scan did not answer as a Scan does, so the bot could not check the 35 update IDs that the delivery report cites."
  describe "noScan" $
    it "says how many update IDs the report cites, and one in the singular" $
      map (checkDetail . noScan Map.empty) [2, 1]
        `shouldBe` ["No Scan is configured to check the 2 update IDs that the delivery report cites.", "No Scan is configured to check the 1 update ID that the delivery report cites."]
  describe "onChainChecks" $ do
    let looking scan report = checking (`onChainChecks` scan) [report] []
        configured = Just "https://93.184.216.34/api/scan"
    it "passes an update ID whose update, whose verdict or both the Scan has, and fails one that the network rejected" $ do
      let looked answer = do
            (checks, paths) <- looking configured ("The update " <> update <> " is on the ledger.") answer
            pure (map checkStatus checks, paths)
          asked = ["/api/scan/v0/events/" <> update]
      mapM looked [public, private "VERDICT_RESULT_ACCEPTED", both, private "VERDICT_RESULT_REJECTED"]
        `shouldReturn` [([Pass], asked), ([Pass], asked), ([Pass], asked), ([Fail], asked)]
    it "leaves unverified an update ID for which the Scan answers 404 or 502, or another service 404, and says which of the three" $ do
      let looked answer = map outcome . fst <$> looking configured ("The update " <> update <> " is on the ledger.") (const answer)
      mapM looked [notFound, (502, Null), (404, object ["message" .= String "Not Found"])]
        `shouldReturn` [[outcome (verdict Map.empty 1 [(update, found)])] | found <- [Missing, Unread, NotScan]]
    it "leaves the update IDs unverified, and none missing, when the answer for one of them or for all is not a Scan's" $ do
      let page = String "<!doctype html><title>Scan</title>"
          mixed rest call = if update `T.isSuffixOf` callPath call then notFound else rest
          looked answer = map outcome . fst <$> looking configured (update <> " and " <> other) answer
      mapM looked [const (200, page), const (404, page), mixed (200, page), mixed (200, object ["update" .= object ["update_id" .= update]]), const (200, object ["update" .= Null, "verdict" .= Null])]
        `shouldReturn` replicate 5 [notAScan]
    it "asks the Scan for the first 20 of the update IDs a report cites, and for no more" $ do
      let cited = ["1220" <> T.justifyRight 64 '0' (T.pack (show n)) | n <- [1 .. 21 :: Int]]
      (checks, paths) <- looking configured (T.unwords cited) public
      map outcome checks `shouldBe` [outcome (verdict Map.empty 21 [(ident, Present) | ident <- take 20 cited])]
      paths `shouldBe` map ("/api/scan/v0/events/" <>) (take 20 cited)
    it "says how many cited update IDs were not checked when no Scan is configured" $ do
      (checks, _) <- looking Nothing ("The updates " <> update <> " and " <> other <> " are on the ledger.") public
      map outcome checks
        `shouldBe` [(Unverified, "No Scan is configured to check the 2 update IDs that the delivery report cites.")]
    it "leaves an update ID unverified when the Scan is at a private address, and reads nothing there" $ do
      (checks, paths) <- looking (Just "https://10.0.0.1/api/scan") update public
      map outcome checks `shouldBe` [outcome (verdict Map.empty 1 [(update, Unread)])]
      paths `shouldBe` []
    it "gives no check for a report that cites no update ID, with a Scan or without" $
      mapM (\scan -> looking scan "The release runs on our node." public) [configured, Nothing]
        `shouldReturn` [([], []), ([], [])]
  where
    notAScan = (Unverified, "The address configured for the Scan did not answer as a Scan does, so the bot could not check the 2 update IDs that the delivery report cites.")
    askedFor call = T.takeWhileEnd (/= '/') (callPath call)
    -- the forms of a Scan's answers: a transaction in which Canton Coin had a
    -- part, without its verdict and with it, a private one, of which it has
    -- the verdict alone, and an ID that it does not have
    public call = (200, object ["update" .= object ["update_id" .= askedFor call, "record_time" .= ("2026-01-04T00:00:00Z" :: Text)], "verdict" .= Null])
    both call = (200, object ["update" .= object ["update_id" .= askedFor call], "verdict" .= object ["update_id" .= askedFor call, "verdict_result" .= ("VERDICT_RESULT_ACCEPTED" :: Text)]])
    private result call = (200, object ["update" .= Null, "verdict" .= object ["update_id" .= askedFor call, "verdict_result" .= (result :: Text)]])
    notFound = (404, object ["error" .= ("Event with id " <> update <> " not found")])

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
