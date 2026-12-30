-- | What is read out of a TOML file by a path of keys, and what becomes of a
-- value of another kind there.
module Dfreview.TomlSpec (spec) where

import Control.Monad ((>=>))
import Data.Maybe (mapMaybe)
import Dfreview.Toml (parseToml, tablesAt, textAt, textsAt)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Toml" $ do
  describe "textsAt" $
    it "gives the strings of an array, an empty one too, and nothing when an item is no string or when no array is there" $
      map (parseToml >=> textsAt ["toolchain", "targets"]) ["[toolchain]\ntargets = [\"a\", \"b\"]\n", "[toolchain]\ntargets = []\n", "[toolchain]\ntargets = [\"a\", 1]\n", "[toolchain]\ntargets = \"a\"\n", "[toolchain]\n"]
        `shouldBe` [Just ["a", "b"], Just [], Nothing, Nothing, Nothing]

  describe "tablesAt" $
    it "gives the tables of an array in their order, without an item that is no table, and none when no array is there" $
      map (fmap (mapMaybe (textAt ["name"]) . tablesAt ["package"]) . parseToml) ["[[package]]\nname = \"acme-cli\"\n\n[[package]]\nname = \"serde\"\n", "package = [1, {name = \"acme-cli\"}]\n", "[package]\nname = \"acme-cli\"\n", "version = 4\n"]
        `shouldBe` [Just ["acme-cli", "serde"], Just ["acme-cli"], Just [], Just []]
