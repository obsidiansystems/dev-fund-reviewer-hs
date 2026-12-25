-- | Which Splice version a delivery asks a LocalNet to run, and the compose
-- invocation that starts it.
module Dfreview.Sandbox.LocalnetSpec (spec, config) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Dfreview.Sandbox.Docker (InternalNetwork (..))
import Dfreview.Sandbox.Localnet
import Dfreview.Sandbox.Names (Labels (..))
import Dfreview.Sandbox.Project (ProjectFiles (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Localnet" $ do
  it "takes the Splice version the project files pin" $ do
    let files = filesWith [(".env", "SPLICE_VERSION=0.9.4\n"), ("README.md", "connect to localhost:2901")]
    pickVersion files versions `shouldBe` Just "0.9.4"

  it "prefers a pin that the bot has pinned too" $ do
    let files = filesWith [(".env", "SPLICE_VERSION=0.7.0\n"), ("Makefile", "SPLICE_VERSION := 0.9.3\n")]
    pickVersion files versions `shouldBe` Just "0.9.3"

  it "takes the MainNet version when a README names the LocalNet endpoints" $ do
    let files = filesWith [("README.md", "The wallet is at wallet.localhost and the ledger at localhost:3901.")]
    pickVersion files versions `shouldBe` Just "0.9.3"

  it "says nothing when the delivery does not name a LocalNet, or has no README" $ do
    pickVersion (filesWith [("README.md", "A library with no node of its own.")]) versions `shouldBe` Nothing
    pickVersion (filesWith []) versions `shouldBe` Nothing

  it "reads no pin in a comment of a .env file, a Makefile, a compose file or a README" $ do
    pickVersion (filesWith [(".env", "# SPLICE_VERSION=0.6.11\nSPLICE_VERSION=0.9.4\n")]) versions `shouldBe` Just "0.9.4"
    pickVersion (filesWith [("Makefile", "SPLICE_VERSION ?= 0.9.4 # moved from 0.6.11_splice-node.tar.gz\n")]) versions `shouldBe` Just "0.9.4"
    pickVersion (filesWith [("compose.yaml", "services:\n  # SPLICE_VERSION: 0.6.11\n  app: {environment: {SPLICE_VERSION: 0.9.4}}\n")]) versions `shouldBe` Just "0.9.4"
    pickVersion (filesWith [("README.md", "<!-- was 0.6.11_splice-node.tar.gz -->\nInstall LocalNet from `0.9.3_splice-node.tar.gz`.\n")]) versions `shouldBe` Just "0.9.3"

  it "reads a pin after a # that starts no comment, in JSON or inside a word" $ do
    pickVersion (filesWith [("scripts/src/lib/version-config.json", "{\"note\": \"see #12\", \"spliceVersion\": \"0.9.4\"}")]) versions `shouldBe` Just "0.9.4"
    pickVersion (filesWith [(".env", "BUNDLE=https://example.org/releases#0.9.4_splice-node.tar.gz\n")]) versions `shouldBe` Just "0.9.4"

  it "reads every pin of a file, so that a later one the bot has pinned counts" $
    pickVersion (filesWith [("Makefile", "SPLICE_VERSION ?= 0.7.0\nnext: SPLICE_VERSION := 0.9.3\n")]) versions `shouldBe` Just "0.9.3"

  it "takes a README's pin only when no version file pins one" $ do
    let readme = ("README.md", "Install LocalNet from `0.6.11_splice-node.tar.gz`.\n")
    pickVersion (filesWith [readme]) versions `shouldBe` Just "0.6.11"
    pickVersion (filesWith [readme, (".env", "SPLICE_VERSION=0.9.4\n")]) versions `shouldBe` Just "0.9.4"

  describe "versionToRun" $
    it "takes the version that the repository pins, or else MainNet's, and says why it takes none when the bot does not pin it or nothing names one" $ do
      let pinning version = filesWith [(".env", "SPLICE_VERSION=" <> version <> "\n")]
      map (`versionToRun` versions) [pinning "0.6.11", filesWith [], pinning "0.7.0"]
        `shouldBe` [Right "0.6.11", Right "0.9.3", Left "the bot pins no images and compose tree for LocalNet 0.7.0"]
      versionToRun (filesWith []) versions{versionsMainnet = ""} `shouldBe` Left "the test environment names no LocalNet version to run"

  describe "composeArgs" $ do
    let args = composeArgs config True 300

    it "starts the release's own compose files from the pulled tree" $ do
      args `shouldSatisfy` containsInOrder ["compose", "-p", "dfr-ln-s0123456789ab", "--project-directory", tree]
      args `shouldSatisfy` containsInOrder ["-f", tree <> "/compose.yaml", "-f", tree <> "/resource-constraints.yaml"]

    it "applies the bot's override and the images by digest after them" $
      args
        `shouldSatisfy` containsInOrder
          [ tree <> "/compose.yaml"
          , "/repo/sandbox/localnet/dfr-ln-override.yaml"
          , "/repo/sandbox/localnet/0.9.3/images.yaml"
          , "up"
          ]

    it "lets compose neither pull nor build an image" $ do
      args `shouldSatisfy` containsInOrder ["--pull", "never"]
      args `shouldSatisfy` elem "--no-build"

    it "leaves out the constraints file when the release has none" $
      composeArgs config False 300 `shouldSatisfy` notElem (tree <> "/resource-constraints.yaml")

  it "gives compose the session's labels and the slice" $ do
    let env = composeEnv config
    lookup "DFR_SESSION" env `shouldBe` Just "s0123456789ab"
    lookup "DFR_DEADLINE" env `shouldBe` Just "1800000000"
    lookup "DFR_CGROUP_PARENT" env `shouldBe` Just "dfreview.slice"
    lookup "DOCKER_NETWORK" env `shouldBe` Just "dfr-ln-s0123456789ab"
    lookup "IMAGE_TAG" env `shouldBe` Just "0.9.3"

  describe "composeProblem" $ do
    it "quotes compose's own error" $
      composeProblem False " Container dfr-ln-s0123456789ab-postgres-1  Healthy\ndependency failed to start: container dfr-ln-s0123456789ab-canton-1 is unhealthy\n"
        `shouldBe` "docker compose did not bring it up: dependency failed to start: container dfr-ln-s0123456789ab-canton-1 is unhealthy"

    it "quotes a long error to its end, which names the cause" $ do
      let failed = "Error response from daemon: failed to create task for container: failed to create shim task: OCI runtime create failed: runc create failed: unable to start container process: error during container init: exec: \"sh\": executable file not found in $PATH: unknown"
      composeProblem False (failed <> "\n") `shouldBe` "docker compose did not bring it up: " <> failed

    it "says only that the time ran out when the time limit ended compose" $
      composeProblem True " Container dfr-ln-s0123456789ab-canton-1  Waiting\n" `shouldBe` "docker compose did not bring it up in time"

    it "says that there was no output when compose printed nothing" $
      composeProblem False "" `shouldBe` "docker compose did not bring it up: no output"

tree :: FilePath
tree = "/srv/bundle/0.9.3/splice-node/docker-compose/localnet"

config :: LocalnetConfig
config =
  LocalnetConfig
    { localnetRepository = "/repo"
    , localnetBundles = "/srv/bundle"
    , localnetVersion = "0.9.3"
    , localnetNetwork =
        InternalNetwork
          { internalName = "dfr-ln-s0123456789ab"
          , internalBridge = "dfrln4"
          , internalSubnet = "10.232.4.0/24"
          , internalIpRange = Nothing
          , internalRole = "localnet"
          }
    , localnetLabels = Labels{labelsSession = "s0123456789ab", labelsDeadline = posixSecondsToUTCTime 1800000000}
    , localnetDataDir = "/srv/sessions/s/w/localnet-pg"
    , localnetLog = "/run/logs/localnet.log"
    }

filesWith :: [(FilePath, Text)] -> ProjectFiles
filesWith = ProjectFiles . Map.fromList

versions :: Versions
versions =
  Versions
    { versionsMainnet = "0.9.3"
    , versionsPinned = Map.fromList [(version, Bundle "https://example.org/bundle.tar.gz" "") | version <- ["0.6.11", "0.9.3"]]
    }

containsInOrder :: [String] -> [String] -> Bool
containsInOrder [] _ = True
containsInOrder _ [] = False
containsInOrder (wanted : rest) (arg : args)
  | wanted == arg = containsInOrder rest args
  | otherwise = containsInOrder (wanted : rest) args
