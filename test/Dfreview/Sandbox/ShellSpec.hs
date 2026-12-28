-- | The names and package versions that may stand in a planned command.
module Dfreview.Sandbox.ShellSpec (spec) where

import Data.Text qualified as T
import Dfreview.Sandbox.Shell (validName, validPackage)
import Dfreview.Types.Claim (Ecosystem (..), PackageVersion (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Shell" $ do
  describe "validName" $
    it "takes up to 64 ASCII letters, digits, dots, dashes and underscores with a letter or a digit first, and no other text" $ do
      filter (not . validName) ["nightly-2026-10-01", "wasm32-unknown-unknown", "acme_sdk", "1.80.0", T.replicate 64 "a"] `shouldBe` []
      filter validName ["", "-g", ".hidden", "acmé", "acme sdk", "acme/sdk", "1.80.0;ls", T.replicate 65 "a"] `shouldBe` []

  describe "validPackage" $
    it "takes an npm package with its scope, a crate and a PyPI package, and refuses an unsafe name or version and a version that npm or Cargo reads as a range" $ do
      let npm = PackageVersion Npm
          crate = PackageVersion Crates "acme-sdk"
      filter (not . validPackage) [npm "@acme/sdk" "1.2.0", crate "1.0.0-rc.1", PackageVersion Pypi "acme-sdk" "5.0"] `shouldBe` []
      filter validPackage [npm "acme/sdk" "1.2.0", npm "@acme/-g" "1.2.0", npm "@acme/sdk" "1.2.0;ls", npm "@acme/sdk" "1.2", crate "1.0"] `shouldBe` []
