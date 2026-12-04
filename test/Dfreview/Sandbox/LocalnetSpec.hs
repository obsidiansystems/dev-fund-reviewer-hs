-- | Which Splice version a delivery asks a LocalNet to run, and the compose
-- invocation that starts it.
module Dfreview.Sandbox.LocalnetSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Dfreview.Sandbox.Localnet (Versions (..), composeArgs, pickVersion)
import Dfreview.Sandbox.Project (ProjectFiles (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Localnet" $ do
  it "takes the Splice version the project files pin" $ do
    let files = filesWith [(".env", "SPLICE_VERSION=0.9.4\n"), ("README.md", "connect to localhost:2901")]
    pickVersion files versions `shouldBe` Just "0.9.4"

  it "prefers a pin whose compose tree is on the host" $ do
    let files = filesWith [(".env", "SPLICE_VERSION=0.9.3\n"), ("Makefile", "SPLICE_VERSION := 0.7.0\n")]
    pickVersion files versions `shouldBe` Just "0.9.3"

  it "takes the MainNet version when a README names the LocalNet endpoints" $ do
    let files = filesWith [("README.md", "The wallet is at wallet.localhost and the ledger at localhost:3901.")]
    pickVersion files versions `shouldBe` Just "0.9.3"

  it "says nothing when the delivery does not name a LocalNet" $ do
    let files = filesWith [("README.md", "A library with no node of its own.")]
    pickVersion files versions `shouldBe` Nothing

  it "runs compose with the tree, its override and no build" $ do
    let args = composeArgs "dfr-ln-session" "/repo/sandbox/localnet/0.9.3"
    args `shouldSatisfy` containsInOrder ["compose", "-p", "dfr-ln-session"]
    args `shouldSatisfy` elem "/repo/sandbox/localnet/0.9.3/compose.yaml"
    args `shouldSatisfy` elem "/repo/sandbox/localnet/dfr-ln-override.yaml"
    args `shouldSatisfy` elem "/repo/sandbox/localnet/0.9.3/images.yaml"
    args `shouldSatisfy` elem "--no-build"
    args `shouldSatisfy` elem "--pull"

filesWith :: [(FilePath, Text)] -> ProjectFiles
filesWith = ProjectFiles . Map.fromList

versions :: Versions
versions =
  Versions
    { versionsMainnet = "0.9.3"
    , versionsCanton = Map.fromList [("3.6.3", "0.9.3"), ("3.6.4", "0.9.4")]
    , versionsPinned = ["0.6.11", "0.9.3"]
    }

containsInOrder :: [String] -> [String] -> Bool
containsInOrder [] _ = True
containsInOrder _ [] = False
containsInOrder (wanted : rest) (arg : args)
  | wanted == arg = containsInOrder rest args
  | otherwise = containsInOrder (wanted : rest) args
