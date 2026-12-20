-- | Tests of reading the package versions a report claims and a milestone
-- promises.
module Dfreview.Checks.VersionsSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Checks.Versions (claimedPackages, linkedReleases, promisedPackages, promisedVerdict)
import Dfreview.Registry (Published (..))
import Dfreview.Types.Check (Check (..), Status (..))
import Dfreview.Types.Claim (Ecosystem (..))
import Dfreview.Types.Milestone (Criterion (..), CriterionKind (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "claimedPackages" claimedSpec
  describe "promisedPackages" $ do
    it "reads a scoped package and its version from a criterion that names npm" $
      promisedPackages [criterion "D7" "@acme/react-native v1.0; Mobile wallet connectivity for React Native applications", criterion "D2" "@acme/vue v1.0; Vue bindings over the shared core", criterion "A8" "@acme/react-native v1.0 published to npm with mobile wallet connectivity demonstrated"]
        `shouldBe` [("@acme/react-native", "1.0")]
    it "reads a version after a capital V or Version, and a criterion that names npm only as npmjs.com" $
      promisedPackages [criterion "D1" "@acme/sdk V1.0 published to npm", criterion "D2" "@acme/cli Version 2.1, listed on npmjs.com"]
        `shouldBe` [("@acme/sdk", "1.0"), ("@acme/cli", "2.1")]
  describe "linkedReleases" $
    it "takes the release tags of the delivered repositories, and none of a library they use" $
      linkedReleases ["acme/sdk"] "The release https://github.com/Acme/sdk/releases/tag/v1.0.0 is built on https://github.com/other/dep/releases/tag/v1.2.0 of a library."
        `shouldBe` ["v1.0.0"]
  describe "promisedVerdict" $ do
    it "says how late the promised version came and what the registry had on the day of the report" $
      checkDetail (promisedVerdict Map.empty (onDay 2026 7 31) [] ("@acme/react-native", "1.0") (Right [Published "0.2.2" (onDay 2026 7 20), Published "1.0.0" (onDay 2026 8 19)]))
        `shouldBe` "The milestone promises npm @acme/react-native 1.0; 1.0.0 was published 19 days after the delivery report, when the latest version was 0.2.2."
    it "takes a later minor release as the promised one, and leaves unverified a promise only a linked release on GitHub may meet" $
      map checkStatus [promisedVerdict Map.empty (onDay 2026 7 31) [] ("@acme/sdk", "1.0") (Right [Published "1.1.0" (onDay 2026 7 25)]), promisedVerdict Map.empty (onDay 2026 7 31) ["v1.0.0"] ("@acme/sdk", "1.0") (Right [Published "0.9.0" (onDay 2026 7 25)])]
        `shouldBe` [Pass, Unverified]
    it "takes no pre-release as the promised version" $
      checkStatus (promisedVerdict Map.empty (onDay 2026 7 31) [] ("@acme/sdk", "1.0") (Right [Published "1.0.0-rc.1" (onDay 2026 7 20), Published "1.0.0" (onDay 2026 8 19)]))
        `shouldBe` Fail
    it "says when no release of the promised version was published, with the latest version on the day of the report and today" $
      checkDetail (promisedVerdict Map.empty (onDay 2026 7 31) [] ("@acme/sdk", "2.0") (Right [Published "1.4.0" (onDay 2026 7 20), Published "1.5.0" (onDay 2026 8 19)]))
        `shouldBe` "The milestone promises npm @acme/sdk 2.0, but no such version has been published; on the delivery date the latest was 1.4.0, and today it is 1.5.0."
    it "says that npm had no version of the package by the day of the report, for a late release and for one never published" $
      map checkDetail [promisedVerdict Map.empty (onDay 2026 7 31) [] ("@acme/sdk", "1.0") (Right [Published "1.0.0" (onDay 2026 8 19)]), promisedVerdict Map.empty (onDay 2026 7 31) [] ("@acme/sdk", "2.0") (Right [Published "1.0.0" (onDay 2026 8 19)])]
        `shouldBe` ["The milestone promises npm @acme/sdk 1.0; 1.0.0 was published 19 days after the delivery report, when npm had no version of it.", "The milestone promises npm @acme/sdk 2.0, but no such version has been published; on the delivery date npm had no version of it, and today the latest is 1.0.0."]
  where
    criterion ident text = Criterion{criterionId = ident, criterionKind = Acceptance, criterionText = text, criterionLine = 1}
    onDay year month dayOfMonth = UTCTime (fromGregorian year month dayOfMonth) 0

claimedSpec :: Spec
claimedSpec = do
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
  it "reads one version after a line of crate pages as the version of each" $
    claimedPackages "**crates.io:** [`acme`](https://crates.io/crates/acme) · [`acme-auth`](https://crates.io/crates/acme-auth), all `0.1.0`"
      `shouldBe` [(Crates, "acme", "0.1.0"), (Crates, "acme-auth", "0.1.0")]
  it "takes no version for a line of crate pages when more than one follows the last" $
    claimedPackages "**crates.io:** [`acme`](https://crates.io/crates/acme) · [`acme-auth`](https://crates.io/crates/acme-auth), at `0.1.0` and `0.2.0`"
      `shouldBe` []
  it "reads a version right after an npm page" $
    claimedPackages "[`@acme/tool`](https://www.npmjs.com/package/@acme/tool) 1.2.3"
      `shouldBe` [(Npm, "@acme/tool", "1.2.3")]
  it "reads a scoped package's version from the next table cell" $
    claimedPackages "| Package | Version | Role |\n|---|---|---|\n| `@acme/core` | 0.6.0 | Wire types |\n| `@acme/client` | 0.2.2 | Payments |"
      `shouldBe` [(Npm, "@acme/core", "0.6.0"), (Npm, "@acme/client", "0.2.2")]
  it "does not take a version further on in the line for an npm page" $
    claimedPackages "[`@acme/tool`](https://www.npmjs.com/package/@acme/tool) works with the templates tagged v1.0.0."
      `shouldBe` []
