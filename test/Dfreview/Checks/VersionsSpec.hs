-- | Tests of reading the package versions a report claims.
module Dfreview.Checks.VersionsSpec (spec) where

import Dfreview.Checks.Versions (claimedPackages)
import Dfreview.Types.Claim (Ecosystem (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "claimedPackages" $ do
  it "reads a scoped package and a version in one code span" $
    claimedPackages "It uses `@acme/tool@1.2.3` in the client."
      `shouldBe` [(Npm, "@acme/tool", "1.2.3")]
  it "reads an unscoped package with a version" $
    claimedPackages "Upgraded `left-pad@4.17.21`."
      `shouldBe` [(Npm, "left-pad", "4.17.21")]
  it "reads an npm page that carries its version" $
    claimedPackages "See https://www.npmjs.com/package/@acme/tool/v/2.0.0 for the release."
      `shouldBe` [(Npm, "@acme/tool", "2.0.0")]
  it "reads a crate page that carries its version" $
    claimedPackages "Pinned at https://crates.io/crates/serde/1.0.200."
      `shouldBe` [(Crates, "serde", "1.0.200")]
  it "reads a PyPI page that carries its version" $
    claimedPackages "Released as https://pypi.org/project/acme-tool/0.4.1/."
      `shouldBe` [(Pypi, "acme-tool", "0.4.1")]
  it "does not claim a package with no version" $
    claimedPackages "It uses `@acme/tool` and https://crates.io/crates/serde."
      `shouldBe` []
  it "does not claim the same version twice" $
    claimedPackages "`@acme/tool@1.2.3` and again `@acme/tool@1.2.3`."
      `shouldBe` [(Npm, "@acme/tool", "1.2.3")]
