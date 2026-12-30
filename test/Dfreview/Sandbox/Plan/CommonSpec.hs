-- | What the planners of several languages share.
module Dfreview.Sandbox.Plan.CommonSpec (spec) where

import Data.Aeson.KeyMap qualified as KeyMap
import Dfreview.Sandbox.Plan.Common (fieldsOf)
import Test.Hspec

spec :: Spec
spec =
  describe "fieldsOf" $
    it "gives the top-level fields of a YAML file, and none of a list or of a text that is not YAML" $
      map fieldsOf ["name: main\nsource: daml\n", "- main\n", "name: [\n"]
        `shouldBe` [KeyMap.fromList [("name", "main"), ("source", "daml")], KeyMap.empty, KeyMap.empty]
