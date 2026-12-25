-- | What a consumer notices of 'Dfreview.Registry': the address part a
-- package name takes, the names a registry's rule refuses, when a
-- registry's answer says each version was published, and their order.
module Dfreview.RegistrySpec (spec) where

import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Registry (Published (..), newestFirst, packagePath, parseHistory)
import Dfreview.Types.Claim (Ecosystem (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "packagePath" $ do
    it "takes a plain npm name" $
      packagePath Npm "lodash" `shouldBe` Just "lodash"

    it "joins a scoped npm name with %2F" $
      packagePath Npm "@acme/ledger" `shouldBe` Just "@acme%2Fledger"

    it "takes a crates.io name with its version" $
      packagePath Crates "serde" `shouldBe` Just "serde"

    it "takes a PyPI name with its version" $
      packagePath Pypi "requests" `shouldBe` Just "requests"

    it "refuses a name that steps out of the address" $ do
      packagePath Npm ".." `shouldBe` Nothing
      packagePath Crates ".." `shouldBe` Nothing
      packagePath Pypi ".." `shouldBe` Nothing

    it "refuses a name that holds a percent sign" $ do
      packagePath Npm "acme%2Fevil" `shouldBe` Nothing
      packagePath Crates "serde%2Fevil" `shouldBe` Nothing
      packagePath Pypi "req%2Fevil" `shouldBe` Nothing

    it "refuses a name that holds a backslash" $ do
      packagePath Npm "acme\\evil" `shouldBe` Nothing
      packagePath Crates "serde\\evil" `shouldBe` Nothing
      packagePath Pypi "req\\evil" `shouldBe` Nothing

    it "refuses an empty name" $ do
      packagePath Npm "" `shouldBe` Nothing
      packagePath Crates "" `shouldBe` Nothing
      packagePath Pypi "" `shouldBe` Nothing

  describe "newestFirst" $
    it "puts the version that was published last first, whatever its number" $
      newestFirst [Published "1.0.0" (onDay 1), Published "0.9.9" (onDay 6), Published "1.1.0" (onDay 3)]
        `shouldBe` [Published "0.9.9" (onDay 6), Published "1.1.0" (onDay 3), Published "1.0.0" (onDay 1)]

  describe "parseHistory" $ do
    it "takes each version of npm's times as published then, and not the record's own created and modified" $
      parseHistory Npm "{\"name\": \"@acme/widget\", \"dist-tags\": {\"latest\": \"1.1.0\"}, \"time\": {\"created\": \"2026-01-01T00:00:00.000Z\", \"1.0.0\": \"2026-01-01T00:00:00.000Z\", \"1.1.0\": \"2026-01-06T00:00:00.000Z\", \"modified\": \"2026-01-07T00:00:00.000Z\"}}"
        `shouldBe` Right [Published "1.0.0" (onDay 1), Published "1.1.0" (onDay 6)]

    it "takes no PyPI version without a file as published, and the first upload of a version's files as when it was" $
      parseHistory Pypi "{\"last_serial\": 7, \"releases\": {\"0.9.0\": [], \"1.0.0\": [{\"filename\": \"acme_widget-1.0.0.tar.gz\", \"upload_time_iso_8601\": \"2026-01-04T00:00:00.000000Z\"}, {\"filename\": \"acme_widget-1.0.0-py3-none-any.whl\", \"upload_time_iso_8601\": \"2026-01-03T00:00:00.000000Z\"}]}}"
        `shouldBe` Right [Published "1.0.0" (onDay 3)]

    it "takes a crates.io version as published when it was created, not when its record last changed, as when it was yanked" $
      parseHistory Crates "{\"crate\": {\"name\": \"acme_widget\", \"created_at\": \"2026-01-01T00:00:00.000000Z\", \"updated_at\": \"2026-01-06T00:00:00.000000Z\"}, \"versions\": [{\"num\": \"1.0.0\", \"created_at\": \"2026-01-02T00:00:00.000000Z\", \"updated_at\": \"2026-01-06T00:00:00.000000Z\", \"yanked\": true}]}"
        `shouldBe` Right [Published "1.0.0" (onDay 2)]

    it "does not take an answer without the registry's record of versions for a package that has none" $
      map (`parseHistory` "{}") [Npm, Crates, Pypi]
        `shouldBe` [Left "the registry's answer holds no time object", Left "the registry's answer holds no versions list", Left "the registry's answer holds no releases object"]
  where
    onDay day = UTCTime (fromGregorian 2026 1 day) 0
