-- | Attaching a LocalNet to a session's run network: the addresses, the
-- docker command lines, the reading of the probe, and that no step takes
-- longer than the session has left.
module Dfreview.Sandbox.Localnet.AttachSpec (spec) where

import Control.Monad (forM_, unless)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.Time (addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Dfreview.Process (Cmd (..))
import Dfreview.Sandbox.Docker (Commands (..), InternalNetwork (..))
import Dfreview.Sandbox.Localnet.Attach
import Dfreview.Sandbox.Names (Labels (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

config :: AttachConfig
config =
  AttachConfig
    { attachProject = "dfr-ln-s0123456789ab"
    , attachRunNetwork =
        InternalNetwork
          { internalName = "dfr-sbx-s0123456789ab-ln"
          , internalBridge = "dfrlr4"
          , internalSubnet = "10.233.4.0/24"
          , internalIpRange = Just "10.233.4.128/25"
          , internalRole = "localnet-run"
          }
    , attachVersion = "0.9.4"
    , attachContainerPrefix = "dfr-sbx-s0123456789ab"
    , attachLabels = Labels{labelsSession = "s0123456789ab", labelsDeadline = posixSecondsToUTCTime 1800000000}
    , attachRuntime = "runsc"
    , attachImage = "sha256:run"
    , attachScripts = "/repo/sandbox/localnet"
    , attachWork = "/s/w/localnet"
    , attachLogDir = "/s/logs"
    }

hasPair :: String -> String -> [String] -> Bool
hasPair flag value args = (flag, value) `elem` zip args (drop 1 args)

spec :: Spec
spec = describe "Dfreview.Sandbox.Localnet.Attach" $ do
  describe "runHosts" $ do
    it "gives the three services fixed addresses below the range Docker assigns from" $ do
      let hosts = runHosts "10.233.4.0/24"
      (hosts >>= lookup "canton") `shouldBe` Just "10.233.4.11"
      (hosts >>= lookup "splice") `shouldBe` Just "10.233.4.12"
      (hosts >>= lookup "nginx") `shouldBe` Just "10.233.4.13"

    it "maps LocalNet's own host names to loopback, where the forwarders listen" $
      (runHosts "10.233.4.0/24" >>= lookup "scan.localhost") `shouldBe` Just "127.0.0.1"

    it "names no host that would reach Postgres" $
      (runHosts "10.233.4.0/24" >>= lookup "postgres") `shouldBe` Nothing

    it "takes no subnet but a /24" $
      runHosts "10.233.0.0/16" `shouldBe` Nothing

  describe "helperArgs" $ do
    let args = helperArgs config [("canton", "10.233.4.11")] "probe" ["/dfr/bin/probe.sh", "10.232.4.5", "10.233.4.1", "192.0.2.10"]

    it "runs the probe under gVisor on the run network, isolated like a run" $ do
      args `shouldSatisfy` hasPair "--runtime" "runsc"
      args `shouldSatisfy` hasPair "--network" "dfr-sbx-s0123456789ab-ln"
      args `shouldSatisfy` hasPair "--cap-drop" "ALL"
      args `shouldSatisfy` hasPair "--user" "1000:1000"
      args `shouldSatisfy` elem "--read-only"
      args `shouldSatisfy` hasPair "--add-host" "canton:10.233.4.11"

    it "labels and names the container so that the reaper finds it" $ do
      args `shouldSatisfy` hasPair "--name" "dfr-sbx-s0123456789ab-ln-probe"
      args `shouldSatisfy` hasPair "--label" "dfreview.session=s0123456789ab"
      args `shouldSatisfy` hasPair "--label" "dfreview.role=localnet-probe"

    it "mounts the scripts read-only and ends with the script and its arguments" $ do
      args `shouldSatisfy` hasPair "-v" "/s/w/localnet/bin:/dfr/bin:ro"
      drop (length args - 6) args `shouldBe` ["sha256:run", "bash", "/dfr/bin/probe.sh", "10.232.4.5", "10.233.4.1", "192.0.2.10"]

  describe "probeProblem" $ do
    let passing = "ok json-api-3975 expected=reach got=reach 200\nok postgres-by-address expected=blocked got=blocked tcp\nprobe done, failures=0\n"

    it "accepts a probe whose every check passed" $
      probeProblem (Just 0) passing `shouldBe` Nothing

    it "refuses the network when Postgres can be reached from it" $
      probeProblem (Just 1) "ok json-api-3975 expected=reach got=reach 200\nFAIL postgres-by-address expected=blocked got=reach tcp 10.232.4.5:5432 rc=0\n"
        `shouldBe` Just "the probe from the run network failed: postgres-by-address expected=blocked got=reach tcp 10.232.4.5:5432 rc=0"

    it "refuses a probe that made no check" $
      probeProblem (Just 0) "" `shouldNotBe` Nothing

    it "refuses a probe that did not end cleanly, whatever it printed" $
      probeProblem Nothing passing `shouldNotBe` Nothing

  describe "routeSource" $ do
    it "reads the host's own address" $
      routeSource "1.1.1.1 via 192.0.2.1 dev eth0 src 192.0.2.10 uid 0\n    cache" `shouldBe` Just "192.0.2.10"

    it "reads nothing from a host with no route" $
      routeSource "RTNETLINK answers: Network is unreachable" `shouldBe` Nothing

  describe "connectArgs" $
    it "puts a container on the network at a fixed address" $
      connectArgs "dfr-sbx-s0123456789ab-ln" "10.233.4.11" "abc123"
        `shouldBe` ["network", "connect", "--ip", "10.233.4.11", "dfr-sbx-s0123456789ab-ln", "abc123"]

  describe "attachLocalnet" $ do
    let printed (Cmd _ args) = pure . Just $ case args of
          "network" : _ -> "true true"
          "inspect" : _ -> "10.232.4.5"
          "-4" : "route" : _ -> "1.1.1.1 via 192.0.2.1 dev eth0 src 192.0.2.10 uid 0"
          _ -> "3f2a1b0c9d8e"

    it "puts no service on the run network after the session's end" $ do
      let docker _ _ args _ _ = fail ("docker " <> unwords args <> " ran after the session's end")
      attachLocalnet Commands{commandsDocker = docker, commandsOutput = printed} (posixSecondsToUTCTime 0) config
        `shouldReturn` Left "the review's run window ended before it was ready"

    it "gives joining the run network, the probe and provisioning no longer than the session has left" $
      withSystemTempDirectory "dfreview-attach" $ \dir -> do
        forM_ ["probe.sh", "provision.sh"] $ \script -> writeFile (dir </> script) ""
        limits <- newIORef []
        let docker _ _ args seconds logFile = do
              unless ("rm" `elem` args) (modifyIORef limits (seconds :))
              writeFile logFile "ok canton"
              pure (Just 0, False)
        end <- addUTCTime 30 <$> getCurrentTime
        _ <- attachLocalnet Commands{commandsDocker = docker, commandsOutput = printed} end config{attachScripts = dir, attachWork = dir </> "work", attachLogDir = dir}
        map (<= 30) <$> readIORef limits `shouldReturn` replicate 5 True
