-- | "Dfreview.Types.Check": which of a review's code checks an id names.
module Dfreview.Types.CheckSpec (spec) where

import Data.Map.Strict qualified as Map
import Dfreview.Config.Rules (check)
import Dfreview.Types.Check (Check (..), Status (..), checkWithId, findingId)
import Test.Hspec

spec :: Spec
spec = describe "checkWithId" $
  it "gives the check that has the id, and nothing for an id that none of them has" $ do
    let made rule = check Map.empty rule Pass "acme/sdk" "found"
        checks = map made ["MS-FILES", "MS-LICENSE"]
    map (fmap checkRule . checkWithId checks . findingId . made) ["MS-LICENSE", "MS-REF"]
      `shouldBe` [Just "MS-LICENSE", Nothing]
