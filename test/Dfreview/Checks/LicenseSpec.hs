-- | Tests of the check of a delivered repository's license.
module Dfreview.Checks.LicenseSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Text (Text)
import Dfreview.Checks.License (licenseChecks, namedLicenses)
import Dfreview.Checks.TestInput (checking, checkingCode, outcome, sdk)
import Dfreview.Types.Check (Check (..), Status (..))
import Dfreview.Types.Milestone (Target (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec = do
  describe "licenseChecks" $ do
    it "says which license GitHub reads in the file at the delivered commit, and links the file, also one with a space in its name" $ do
      (checks, asked) <- checkingCode licenseChecks ["The code is open source."] [(sdk, [("LICENSE-Apache 2.0", "")])] (const (200, licensed "Apache-2.0"))
      map outcome checks `shouldBe` [(Pass, "LICENSE-Apache 2.0 is in acme/sdk at 0123456789ab, and GitHub reads it as Apache-2.0.")]
      map checkUrl checks `shouldBe` [Just "https://github.com/acme/sdk/blob/0123456789abcdef/LICENSE-Apache%202.0"]
      asked `shouldBe` ["/repos/acme/sdk/license?ref=0123456789abcdef"]
    it "leaves to a person a repository whose license is none of those that the report names, and passes one whose license is among them" $ do
      let said name = fst <$> checkingCode (fmap (map outcome) . licenseChecks) ["The kit is under MIT.\n\nThe tool is under the Apache License 2.0."] [(sdk, [("LICENSE", "")])] (const (200, licensed name))
      said "BSD-3-Clause" `shouldReturn` [(Unverified, "The delivery report names Apache-2.0 and MIT, and GitHub reads the license of acme/sdk at 0123456789ab as BSD-3-Clause; the report may name the license of another work.")]
      said "MIT" `shouldReturn` [(Pass, "LICENSE is in acme/sdk at 0123456789ab, and GitHub reads it as MIT.")]
    it "passes a license that it does not look for in the report, by the name that GitHub gives it, and says where GitHub names none or could not be read" $ do
      let said answer = fst <$> checkingCode (fmap (map outcome) . licenseChecks) ["The code is under MIT."] [(sdk, [("LICENSE", "")])] (const answer)
          noName = ", and GitHub names no license for it."
      mapM said [(200, licensed "EPL-2.0"), (200, licensed "NOASSERTION"), (404, Null), (500, Null)]
        `shouldReturn` [ [(Pass, "LICENSE is in acme/sdk at 0123456789ab" <> ending)]
                       | ending <- [", and GitHub reads it as EPL-2.0.", noName, noName, "; the review could not read from GitHub which license it is."]
                       ]
    it "names the file for each of two licenses, and does not ask GitHub, which names one alone" $
      checkingCode (fmap (map outcome) . licenseChecks) ["The code is under MIT."] [(sdk, [("LICENSE-APACHE", ""), ("LICENSE-MIT", "")])] (const (200, licensed "Apache-2.0"))
        `shouldReturn` ([(Pass, "LICENSE-APACHE and LICENSE-MIT are in acme/sdk at 0123456789ab; the review did not ask GitHub which licenses they are.")], [])
    it "fails each commit without a license file and leaves one whose code could not be read unverified, and asks GitHub about none of them" $ do
      checkingCode (fmap (map outcome) . licenseChecks) [] [(target, [("src/App.js", "")]) | target <- [sdk, sdk{targetRepo = "acme/web"}]] (const (200, licensed "MIT"))
        `shouldReturn` ([(Fail, repo <> " has no license file at the delivered commit 0123456789ab.") | repo <- ["acme/sdk", "acme/web"]], [])
      checking (fmap (map outcome) . licenseChecks) [] [sdk{targetRepo = "acme/cli"}] (const (200, licensed "MIT"))
        `shouldReturn` ([(Unverified, "The delivered code of acme/cli at 0123456789ab could not be read.")], [])
    it "links the delivered commit that has no license file" $
      checkingCode (fmap (map checkUrl) . licenseChecks) [] [(sdk, [("src/App.js", "")])] (const (404, Null))
        `shouldReturn` ([Just "https://github.com/acme/sdk/tree/0123456789abcdef"], [])
  describe "namedLicenses" $
    it "reads the ways to write each license, a bare BSD as either of the two, and no other work of Apache" $
      map
        namedLicenses
        ["Apache-2.0", "Apache License, Version 2.0", "Apache Software License 2.0", "(MIT)", "BSD 2-Clause", "BSD-3-Clause", "the BSD license", "MPL 2.0", "Mozilla Public License 2.0", "GPLv3", "AGPL-3.0", "Apache Kafka, Apache 2.4, permitted, LGPL, GPLv2"]
        `shouldBe` [["Apache-2.0"], ["Apache-2.0"], ["Apache-2.0"], ["MIT"], ["BSD-2-Clause"], ["BSD-3-Clause"], ["BSD-2-Clause", "BSD-3-Clause"], ["MPL-2.0"], ["MPL-2.0"], ["GPL-3.0"], ["AGPL-3.0"], []]

-- | GitHub's answer on a repository whose license file it reads as this one.
licensed :: Text -> Value
licensed name = object ["license" .= object ["spdx_id" .= name]]
