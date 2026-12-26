-- | Tests of reading the package versions a report claims and a milestone
-- promises.
module Dfreview.Checks.VersionsSpec (spec) where

import Data.Aeson (Value (..))
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Checks.Input (CheckInput (..), reportText)
import Dfreview.Checks.TestInput (checking, outcome)
import Dfreview.Checks.Versions (claimVerdict, claimedPackages, linkedReleases, listedPackages, neverPublished, promisedPackages, promisedVerdict, registryVerdict, unclaimedPromises, versionChecks)
import Dfreview.Config.Rules (Rule (..))
import Dfreview.Registry (Published (..))
import Dfreview.StandIn (recorded)
import Dfreview.Types.Check (Check (..), CheckCode (..), Severity (..), Status (..))
import Dfreview.Types.Claim (Ecosystem (..), PackageVersion (..))
import Dfreview.Types.Milestone (Criterion (..), CriterionKind (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec = do
  describe "claimedPackages" claimedSpec
  describe "registryVerdict" $ do
    it "fails a version that was never published where the report says which registry it means, and leaves it unverified elsewhere" $ do
      let said report = map (\c -> (outcome c, checkCode c)) <$> mapM (\claim -> claimed claim [report] (Right [])) (claimedPackages report)
      mapM said ["Published to npm: `acme-sdk@0.1.0`.", "Published to npm (0.1.0): `@acme/sdk`.", "It uses `@acme/sdk@0.1.0`.", "Released at https://crates.io/crates/acme/0.1.0", "The SDK is `acme-sdk@0.1.0`."]
        `shouldReturn` [ [((Fail, "The delivery report names npm acme-sdk@0.1.0, which was never published."), Just Absent)]
                       , [((Fail, "The delivery report gives 0.1.0 for the npm packages it lists, and npm @acme/sdk@0.1.0 was never published."), Just Absent)]
                       , [((Fail, "The delivery report names npm @acme/sdk@0.1.0, which was never published."), Just Absent)]
                       , [((Fail, "The delivery report names crate acme@0.1.0, which was never published."), Just Absent)]
                       , [((Unverified, "npm acme-sdk@0.1.0 was never published, and this check could not tell whether the delivery report means npm or another registry."), Nothing)]
                       ]
    it "takes a package with no scope for npm's where the report links its page on npm or a paragraph that claims it names npm, and not where that paragraph names a crate too" $ do
      let status report = checkStatus <$> claimed (npm "acme-sdk" "0.1.0") [report] (Right [])
      mapM status ["The crate's twin is `acme-sdk@0.1.0`.\n\nSee https://www.npmjs.com/package/acme-sdk.", "The NPM packages:\n- `acme-sdk@0.1.0`", "The SDK is `acme-sdk@0.1.0`.\n\nGet `acme-sdk@0.1.0` from npmjs.com."]
        `shouldReturn` [Fail, Fail, Fail]
      mapM status ["The app is on npm.\n\nThe SDK is `acme-sdk@0.1.0`.", "On npm and crates.io: `acme-sdk@0.1.0`.", "The npm package and the crate are `acme-sdk@0.1.0`.", "Cargo installs `acme-sdk@0.1.0`, and npm the app."]
        `shouldReturn` [Unverified, Unverified, Unverified, Unverified]
    it "makes a version published after the day of the report a minor finding, which links the version's page on its registry" $ do
      late <- claimed (npm "@acme/sdk" "1.0.0") ["It uses `@acme/sdk@1.0.0`."] (Right [Published "1.0.0" (onDay 2026 1 6)])
      outcome late `shouldBe` (Fail, "npm @acme/sdk@1.0.0 was published 2026-01-06, after the delivery report.")
      (checkSeverity late, checkUrl late) `shouldBe` (Minor, Just "https://www.npmjs.com/package/@acme/sdk/v/1.0.0")
    it "passes a version published later on the day of the report, and leaves one unverified while the registry could not be read or that day is not known" $ do
      let status report answer = outcome <$> claimed (npm "@acme/sdk" "1.0.0") report answer
          sameDay = Right [Published "1.0.0" (UTCTime (fromGregorian 2026 1 5) 82800)]
      sequence [status ["It uses `@acme/sdk@1.0.0`."] sameDay, status ["It uses `@acme/sdk@1.0.0`."] (Left "the registry answered 503"), status [] sameDay]
        `shouldReturn` [ (Pass, "@acme/sdk 1.0.0 was published 2026-01-05, by the day of the delivery report.")
                       , (Unverified, "the npm registry could not be read for @acme/sdk: the registry answered 503")
                       , (Unverified, "the day of the delivery report is not known, so whether the version was out by then is not known")
                       ]
  describe "neverPublished" $
    it "says what the report wrote of a version npm never had: the version it gives the npm packages it lists, or the package at that version" $
      map (neverPublished (listedPackages "Two libraries are published to npm (0.4.0), both built on `@acme/base`:\n  - `@acme/core`\n  - `@acme/react`\n\nIt also uses `@acme/tool@1.2.3`.")) [PackageVersion Npm "@acme/base" "0.4.0", PackageVersion Npm "@acme/tool" "1.2.3"]
        `shouldBe` ["The delivery report gives 0.4.0 for the npm packages it lists, and npm @acme/base@0.4.0 was never published.", "The delivery report names npm @acme/tool@1.2.3, which was never published."]
  describe "promisedPackages" $ do
    it "reads a scoped package and its version from a criterion that names npm" $
      promisedPackages [criterion "D7" "@acme/react-native v1.0; Mobile wallet connectivity for React Native applications", criterion "D2" "@acme/vue v1.0; Vue bindings over the shared core", criterion "A8" "@acme/react-native v1.0 published to npm with mobile wallet connectivity demonstrated"]
        `shouldBe` [npm "@acme/react-native" "1.0"]
    it "reads a version after a capital V, Version or @v, and a criterion that names npm only as npmjs.com" $
      promisedPackages [criterion "D1" "@acme/sdk V1.0 published to npm", criterion "D2" "@acme/cli Version 2.1, listed on npmjs.com", criterion "D3" "@acme/react@v0.3 published to npm"]
        `shouldBe` [npm "@acme/sdk" "1.0", npm "@acme/cli" "2.1", npm "@acme/react" "0.3"]
    it "reads each package a criterion names at a version, and once a promise that two criteria make" $
      promisedPackages [criterion "D1" "@acme/sdk@1.2.3 and @acme/cli 2.0 published to npm", criterion "A1" "@acme/sdk@1.2.3 is on npm"]
        `shouldBe` [npm "@acme/sdk" "1.2.3", npm "@acme/cli" "2.0"]
    it "reads neither a major version alone, nor a pre-release, nor a package with no scope" $
      promisedPackages [criterion "D1" "@acme/sdk v1, @acme/react v1.0.0-rc.1 and acme-cli v1.0 published to npm"]
        `shouldBe` []
  describe "unclaimedPromises" $
    it "leaves out a promise that a claimed npm version of the package meets, and keeps one that an older version or another registry's does not" $
      unclaimedPromises [PackageVersion Npm "@acme/sdk" "1.2.0", PackageVersion Npm "@acme/cli" "0.9.0", PackageVersion Crates "@acme/vue" "1.0.0"] [npm "@acme/sdk" "1.0", npm "@acme/cli" "1.0", npm "@acme/vue" "1.0"]
        `shouldBe` [npm "@acme/cli" "1.0", npm "@acme/vue" "1.0"]
  describe "linkedReleases" $ do
    it "takes the release tags of the delivered repositories, also one that ends a sentence, and none of a library they use" $
      linkedReleases ["acme/docs", "acme/sdk"] "It is built on https://github.com/other/dep/releases/tag/v1.2.0 of a library, and released as https://github.com/Acme/sdk/releases/tag/v1.0.0."
        `shouldBe` ["v1.0.0"]
    it "reads a tag with a scope as GitHub's address writes it, one before a comma or in a code span, and one from the address of a release's file" $
      linkedReleases ["acme/sdk"] "The releases https://github.com/acme/sdk/releases/tag/%40acme%2Fsdk%401.0.0, `http://www.GitHub.com/acme/sdk/releases/tag/v1.1.0` and https://github.com/acme/sdk/releases/download/v1.2.0/sdk.tgz."
        `shouldBe` ["@acme/sdk@1.0.0", "v1.1.0", "v1.2.0"]
  describe "promisedVerdict" $ do
    it "says how late the promised version came and what the registry had on the day of the report" $
      checkDetail (verdict [] (npm "@acme/react-native" "1.0") (Right [Published "0.2.2" (onDay 2026 7 20), Published "1.0.0" (onDay 2026 8 19)]))
        `shouldBe` "The milestone promises npm @acme/react-native 1.0; 1.0.0 was published 19 days after the delivery report, when the latest version was 0.2.2."
    it "takes a later minor release as the promised one, and leaves unverified a promise only a linked release on GitHub may meet" $
      map checkStatus [verdict [] (npm "@acme/sdk" "1.0") (Right [Published "1.1.0" (onDay 2026 7 25)]), verdict ["v1.0.0"] (npm "@acme/sdk" "1.0") (Right [Published "0.9.0" (onDay 2026 7 25)])]
        `shouldBe` [Pass, Unverified]
    it "passes a promise that npm met in time, also when the report links a release on GitHub at that version" $
      checkStatus (verdict ["v1.0.0"] (npm "@acme/sdk" "1.0") (Right [Published "1.0.0" (onDay 2026 7 25)]))
        `shouldBe` Pass
    it "takes no pre-release as the promised version" $
      checkStatus (verdict [] (npm "@acme/sdk" "1.0") (Right [Published "1.0.0-rc.1" (onDay 2026 7 20), Published "1.0.0" (onDay 2026 8 19)]))
        `shouldBe` Fail
    it "says when no release of the promised version was published, with the latest version on the day of the report and today" $
      checkDetail (verdict [] (npm "@acme/sdk" "2.0") (Right [Published "1.4.0" (onDay 2026 7 20), Published "1.5.0" (onDay 2026 8 19)]))
        `shouldBe` "The milestone promises npm @acme/sdk 2.0, but no such version has been published; on the delivery date the latest was 1.4.0, and today it is 1.5.0."
    it "gives the latest version once when none came after the day of the report" $
      checkDetail (verdict [] (npm "@acme/sdk" "2.0") (Right [Published "1.4.0" (onDay 2026 7 20)]))
        `shouldBe` "The milestone promises npm @acme/sdk 2.0, but no such version has been published; on the delivery date the latest was 1.4.0."
    it "says that npm had no version of the package by the day of the report, for a release one day late and for one never published" $
      map checkDetail [verdict [] (npm "@acme/sdk" "1.0") (Right [Published "1.0.0" (onDay 2026 8 1)]), verdict [] (npm "@acme/sdk" "2.0") (Right [Published "1.0.0" (onDay 2026 8 19)])]
        `shouldBe` ["The milestone promises npm @acme/sdk 1.0; 1.0.0 was published 1 day after the delivery report, when npm had no version of it.", "The milestone promises npm @acme/sdk 2.0, but no such version has been published; on the delivery date npm had no version of it, and today the latest is 1.0.0."]
    it "says that npm had no version of a package it does not hold" $
      checkDetail (verdict [] (npm "@acme/sdk" "1.0") (Right []))
        `shouldBe` "The milestone promises npm @acme/sdk 1.0, but no such version has been published; on the delivery date npm had no version of it."
    it "names the first release that meets the promise, and counts one published later on the day of the report" $
      map (checkDetail . verdict [] (npm "@acme/sdk" "1.0") . Right) [[Published "1.1.0" (onDay 2026 7 25), Published "1.0.0" (onDay 2026 7 20)], [Published "1.0.0" (UTCTime (fromGregorian 2026 7 31) 82800)]]
        `shouldBe` [ "@acme/sdk 1.0.0 was published 2026-07-20, by the day of the delivery report, as the milestone promises."
                   , "@acme/sdk 1.0.0 was published 2026-07-31, by the day of the delivery report, as the milestone promises."
                   ]
    it "fails a promise when npm has only an older release and the next major version, and each linked release is at another version or of another package" $
      checkStatus (verdict ["v0.9.0", "v1.2.0-rc.1", "nightly", "@acme/cli@1.2.0", "@acme/sdk-react@1.2.0"] (npm "@acme/sdk" "1.2") (Right [Published "1.1.0" (onDay 2026 7 20), Published "2.0.0" (onDay 2026 7 25)]))
        `shouldBe` Fail
    it "leaves unverified a promise npm met only after the report when the report links a release at that version" $
      map (\tag -> checkStatus (verdict [tag] (npm "@acme/sdk" "1.0") (Right [Published "1.0.0" (onDay 2026 8 19)]))) ["@acme/sdk@1.0.0", "@acme/sdk-v1.0.0", "@acme/sdk/v1.0.0"]
        `shouldBe` [Unverified, Unverified, Unverified]
    it "takes a linked release tagged v1.0 for a promise of 1.0.0, and no pre-release tag" $
      map (\tag -> checkStatus (verdict [tag] (npm "@acme/sdk" "1.0.0") (Right []))) ["v1.0", "v1.0.0-rc.1"]
        `shouldBe` [Unverified, Fail]
    it "makes a late release a minor finding, and a version never published one of the rule's own severity, marked absent" $ do
      let found = map (promisedVerdict (Map.singleton "MS-VERSION" versionRule) (onDay 2026 7 31) [] (npm "@acme/sdk" "1.0") . Right) [[Published "1.0.0" (onDay 2026 8 19)], []]
      map checkSeverity found `shouldBe` [Minor, Major]
      map checkCode found `shouldBe` [Nothing, Just Absent]
    it "is unverified when npm could not be read, and says why and where npm lists the package's versions" $ do
      let unread = verdict [] (npm "@acme/sdk" "1.0") (Left "the registry answered 503")
      checkStatus unread `shouldBe` Unverified
      checkDetail unread `shouldBe` "the npm registry could not be read for @acme/sdk: the registry answered 503"
      checkUrl unread `shouldBe` Just "https://www.npmjs.com/package/@acme/sdk?activeTab=versions"
    it "holds the package that the milestone promises" $
      checkPackage (verdict [] (npm "@acme/sdk" "1.0") (Right [])) `shouldBe` Just "@acme/sdk"
  describe "claimVerdict" $
    it "names the version with its registry, links its page there and holds the package" $ do
      let about claim = (checkSubject claim, checkUrl claim, checkPackage claim)
      about (claimVerdict Map.empty (npm "@acme/sdk" "1.0.0") Pass "It is there.")
        `shouldBe` ("npm @acme/sdk@1.0.0", Just "https://www.npmjs.com/package/@acme/sdk/v/1.0.0", Just "@acme/sdk")
      about (claimVerdict Map.empty (PackageVersion Pypi "acme-tool" "0.4.1") Pass "It is there.")
        `shouldBe` ("PyPI package acme-tool@0.4.1", Just "https://pypi.org/project/acme-tool/0.4.1/", Just "acme-tool")
  describe "versionChecks" $
    it "takes a claimed version published after the cutoff for one never published, and without a cutoff says that it came after the report" $ do
      let answer = recorded "{\"time\": {\"1.0.0\": \"2026-01-04T00:00:00.000Z\", \"1.1.0\": \"2026-01-06T00:00:00.000Z\"}}"
          upTo cutoff = map outcome . fst <$> checking (\input -> versionChecks input{inputAsOf = cutoff}) ["On npm as `@acme/sdk@1.0.0` and `@acme/sdk@1.1.0`."] [] (const (200, answer))
          inTime = (Pass, "@acme/sdk 1.0.0 was published 2026-01-04, by the day of the delivery report.")
      upTo (Just (onDay 2026 1 5)) `shouldReturn` [inTime, (Fail, "The delivery report names npm @acme/sdk@1.1.0, which was never published.")]
      upTo Nothing `shouldReturn` [inTime, (Fail, "npm @acme/sdk@1.1.0 was published 2026-01-06, after the delivery report.")]
  where
    npm = PackageVersion Npm
    -- the check of a version that these comments of 5 January claim, when its registry gives this answer
    claimed claim report answer = fst <$> checking (\input -> pure (registryVerdict input{inputRules = Map.singleton "MS-VERSION" versionRule} (reportText (inputContext input)) claim answer)) report [] (const (404, Null))
    criterion ident text = Criterion{criterionId = ident, criterionKind = Acceptance, criterionText = text, criterionRaw = Nothing, criterionLine = 1}
    onDay year month dayOfMonth = UTCTime (fromGregorian year month dayOfMonth) 0
    -- the verdict on a promise, in a report of 31 July
    verdict = promisedVerdict Map.empty (onDay 2026 7 31)
    versionRule = Rule{ruleId = "MS-VERSION", ruleSeverity = Major, ruleTitle = "Package versions"}

claimedSpec :: Spec
claimedSpec = do
  it "reads a scoped package and a version in one code span" $
    claimedPackages "It uses `@acme/tool@1.2.3` in the client."
      `shouldBe` [PackageVersion Npm "@acme/tool" "1.2.3"]
  it "reads an unscoped package with a version" $
    claimedPackages "Upgraded `left-pad@4.17.21`."
      `shouldBe` [PackageVersion Npm "left-pad" "4.17.21"]
  it "reads an npm page that carries its version" $
    claimedPackages "See https://www.npmjs.com/package/@acme/tool/v/2.0.0 for the release."
      `shouldBe` [PackageVersion Npm "@acme/tool" "2.0.0"]
  it "reads a crate page that carries its version" $
    claimedPackages "Pinned at https://crates.io/crates/serde/1.0.200."
      `shouldBe` [PackageVersion Crates "serde" "1.0.200"]
  it "reads a PyPI page that carries its version" $
    claimedPackages "Released as https://pypi.org/project/acme-tool/0.4.1/."
      `shouldBe` [PackageVersion Pypi "acme-tool" "0.4.1"]
  it "does not claim a package with no version" $
    claimedPackages "It uses `@acme/tool` and https://crates.io/crates/serde."
      `shouldBe` []
  it "does not claim the same version twice" $
    claimedPackages "`@acme/tool@1.2.3` and again `@acme/tool@1.2.3`."
      `shouldBe` [PackageVersion Npm "@acme/tool" "1.2.3"]
  it "reads one version after a line of crate pages as the version of each" $
    claimedPackages "**crates.io:** [`acme`](https://crates.io/crates/acme) · [`acme-auth`](https://crates.io/crates/acme-auth), all `0.1.0`"
      `shouldBe` [PackageVersion Crates "acme" "0.1.0", PackageVersion Crates "acme-auth" "0.1.0"]
  it "takes no version for a line of crate pages when more than one follows the last" $
    claimedPackages "**crates.io:** [`acme`](https://crates.io/crates/acme) · [`acme-auth`](https://crates.io/crates/acme-auth), at `0.1.0` and `0.2.0`"
      `shouldBe` []
  it "reads a version right after an npm page" $
    claimedPackages "[`@acme/tool`](https://www.npmjs.com/package/@acme/tool) 1.2.3"
      `shouldBe` [PackageVersion Npm "@acme/tool" "1.2.3"]
  it "reads a scoped package's version from the next table cell" $
    claimedPackages "| Package | Version | Role |\n|---|---|---|\n| `@acme/core` | 0.6.0 | Wire types |\n| `@acme/client` | 0.2.2 | Payments |"
      `shouldBe` [PackageVersion Npm "@acme/core" "0.6.0", PackageVersion Npm "@acme/client" "0.2.2"]
  it "does not take a version further on in the line for an npm page" $
    claimedPackages "[`@acme/tool`](https://www.npmjs.com/package/@acme/tool) works with the templates tagged v1.0.0."
      `shouldBe` []
  it "gives the version written right after npm to each scoped package of its paragraph, and to no path, command or package of another paragraph" $
    claimedPackages "The CLI is published to npm as `@acme/cli`.\n\nTwo libraries are published to npm (0.4.0):\n  - `@acme/core` (in `packages/core`)\n  - `@acme/react`, added with `pnpm add @acme/react`"
      `shouldBe` [PackageVersion Npm "@acme/core" "0.4.0", PackageVersion Npm "@acme/react" "0.4.0"]
  it "reads the version right after npm in bold and right after npmjs.com, with a v, in a code span or of a pre-release" $
    map claimedPackages ["`@acme/sdk` is available via **npm** (v0.4.0).", "`@acme/sdk` is available in __NPM__ (`0.4.0`).", "`@acme/sdk` is available at npmjs.com (0.4.0-rc.1).", "`@acme/sdk` is available on https://www.npmjs.com (0.4.0)."]
      `shouldBe` [[PackageVersion Npm "@acme/sdk" "0.4.0"], [PackageVersion Npm "@acme/sdk" "0.4.0"], [PackageVersion Npm "@acme/sdk" "0.4.0-rc.1"], [PackageVersion Npm "@acme/sdk" "0.4.0"]]
  it "reads a version in bold or in italics after npm" $
    map claimedPackages ["`@acme/sdk` is on npm (**0.4.0**).", "`@acme/sdk` is on npm (_0.4.0-rc.1_)."]
      `shouldBe` [[PackageVersion Npm "@acme/sdk" "0.4.0"], [PackageVersion Npm "@acme/sdk" "0.4.0-rc.1"]]
  it "gives the version written right after npm to no package of a paragraph that names packages of two scopes" $
    claimedPackages "Two libraries are published to npm (0.4.0), both built on `@other/sdk`:\n  - `@acme/core`\n  - `@acme/react`"
      `shouldBe` []
  it "gives no version to the packages of a paragraph that writes two after npm, and gives one written twice once" $
    map claimedPackages ["`@acme/core` went from npm (0.3.0) to npm (0.4.0).", "`@acme/core` is on npm (0.3.0 and 0.4.0).", "`@acme/core` is on npm (0.4.0), and the CLI too is on npm (0.4.0)."]
      `shouldBe` [[], [], [PackageVersion Npm "@acme/core" "0.4.0"]]
  it "takes neither npm's own version nor one further on, past other words, for the scoped packages" $
    map claimedPackages ["Use npm 10.2.4 to install `@acme/sdk`.", "Node 20.11.1 and `npm` 10.2.4 build `@acme/sdk`.", "Tested with node: 20.11.1 and npm: 10.2.4, as `@acme/sdk` asks.", "Built with Node.js (20.11.1) and npm (10.2.4), as `@acme/sdk` asks.", "The SDK is on npm as `@acme/sdk` and runs on Canton 3.5.7."]
      `shouldBe` [[], [], [], [], []]
  it "ends the paragraph of the version written right after npm at a line of spaces, as at an empty line" $
    claimedPackages "Two libraries are published to npm (0.4.0):\n  - `@acme/core`\n  - `@acme/react`\n  \nThe CLI is published to npm as `@acme/cli`."
      `shouldBe` [PackageVersion Npm "@acme/core" "0.4.0", PackageVersion Npm "@acme/react" "0.4.0"]
