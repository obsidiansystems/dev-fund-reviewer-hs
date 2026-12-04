-- | What a consumer notices of 'Dfreview.Registry': the address part a
-- package name takes, and the names a registry's rule refuses.
module Dfreview.RegistrySpec (spec) where

import Dfreview.Registry (packagePath)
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

