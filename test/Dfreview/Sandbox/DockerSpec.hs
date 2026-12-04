-- | The docker command line of a run's two phases: the isolation flags, the
-- limits, and the network each phase joins.
module Dfreview.Sandbox.DockerSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (ContainerLimits (..))
import Dfreview.Sandbox.Docker (NetworkPlan (..), Phase (..), containerArgs)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Docker" $ do
  let argsOf phase = containerArgs limits "runsc" "sha256:run" "dfr-sbx-a1" "/tmp/a1" phase "true" network
      onLocalnet = containerArgs limits "runsc" "sha256:run" "dfr-sbx-a1" "/tmp/a1" Test "true" network {networkTest = "dfr-ln-session"}

  it "runs under the gVisor runtime without privileges" $ do
    let args = argsOf Fetch
    args `shouldSatisfy` hasPair "--runtime" "runsc"
    args `shouldSatisfy` hasPair "--cap-drop" "ALL"
    args `shouldSatisfy` hasPair "--security-opt" "no-new-privileges"
    args `shouldSatisfy` elem "--read-only"
    args `shouldSatisfy` notElem "--privileged"

  it "holds the container to the limits of the review" $ do
    let args = argsOf Fetch
    args `shouldSatisfy` hasPair "--memory" "8g"
    args `shouldSatisfy` hasPair "--memory-swap" "8g"
    args `shouldSatisfy` hasPair "--cpus" "4"
    args `shouldSatisfy` hasPair "--pids-limit" "4096"

  it "fetches on the proxy network of the session" $ do
    valueAfter (argsOf Fetch) "--network" `shouldBe` Just "dfr-sbx-session"

  it "tests with no network when the run has no LocalNet" $ do
    valueAfter (argsOf Test) "--network" `shouldBe` Just "none"

  it "tests on the LocalNet network when the run has one" $ do
    valueAfter onLocalnet "--network" `shouldBe` Just "dfr-ln-session"

  it "points phase 1's tools at the session's proxy" $ do
    let args = argsOf Fetch
    args `shouldSatisfy` hasPair "-e" ("HTTPS_PROXY=" <> T.unpack proxyUrl)
    args `shouldSatisfy` hasPair "-e" ("https_proxy=" <> T.unpack proxyUrl)

limits :: ContainerLimits
limits = ContainerLimits {containerCpus = 4, containerMemoryGiB = 8, containerPids = 4096, containerTmpGiB = 2, containerLogMiB = 50}

proxyUrl :: Text
proxyUrl = "http://10.231.4.2:3128"

network :: NetworkPlan
network =
  NetworkPlan
    { networkFetch = "dfr-sbx-session"
    , networkTest = ""
    , networkProxyUrl = proxyUrl
    , networkHosts = []
    }

valueAfter :: [String] -> String -> Maybe String
valueAfter [] _ = Nothing
valueAfter (flag : value : rest) wanted
  | flag == wanted = Just value
  | otherwise = valueAfter (value : rest) wanted
valueAfter [_] _ = Nothing

hasPair :: String -> String -> [String] -> Bool
hasPair flag value = go
  where
    go [] = False
    go (arg : rest)
      | arg == flag = case rest of
          (next : _) -> next == value || go rest
          [] -> False
      | otherwise = go rest
