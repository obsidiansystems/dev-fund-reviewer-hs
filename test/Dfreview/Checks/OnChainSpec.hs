-- | Tests of reading the update IDs a report cites.
module Dfreview.Checks.OnChainSpec (spec) where

import Data.Text (Text)
import Dfreview.Checks.OnChain (updateIds)
import Test.Hspec (Spec, describe, it, shouldBe)

update :: Text
update = "1220" <> "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

other :: Text
other = "1220" <> "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"

spec :: Spec
spec = describe "updateIds" $ do
  it "reads an update ID" $
    updateIds ("The update " <> update <> " is on the Scan.")
      `shouldBe` [update]
  it "does not read the update part of a party ID" $
    updateIds ("Party Alice::" <> update <> " signed it.") `shouldBe` []
  it "reads a real update even when a party ID is near" $
    updateIds ("Alice::" <> other <> " sent " <> update <> ".") `shouldBe` [update]
  it "finds each update once" $
    updateIds (update <> " and " <> update) `shouldBe` [update]
