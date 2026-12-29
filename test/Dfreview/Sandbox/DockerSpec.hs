-- | The docker command line of each phase of a run: the isolation flags, the
-- limits, the labels, and the network each phase joins.
module Dfreview.Sandbox.DockerSpec (spec) where

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Dfreview.Config.Limits (ContainerLimits (..))
import Dfreview.Environment (withVariable)
import Dfreview.Sandbox.Docker
import Dfreview.Sandbox.Names (Labels (..))
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hClose, hGetLine)
import System.IO.Temp (withSystemTempDirectory, withSystemTempFile)
import System.Posix.Files (setFileMode)
import System.Process (CreateProcess (..), StdStream (..), createPipe, getProcessExitCode, proc, withCreateProcess)
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Docker" $ do
  let argsOf phase = containerArgs limits container{containerPhase = phase}
      onLocalnet phase = containerArgs limits container{containerPhase = phase, containerNetwork = network{networkTest = "dfr-ln-session", networkHosts = [("canton", "10.233.4.11")]}}

  it "keeps the first bytes of a command's output and says where it was cut" $
    withSystemTempFile "log" $ \path out -> do
      (readEnd, writeEnd) <- createPipe
      BS.hPut writeEnd (BC.replicate 100 'a')
      hClose writeEnd
      copyCapped 10 readEnd out
      hClose out
      kept <- BS.readFile path
      kept `shouldBe` BC.replicate 10 'a' <> "\n[dfreview] the log was cut at 10 bytes\n"

  it "reads back a log that was cut inside a letter, and nothing when there is no log" $
    withSystemTempFile "log" $ \path out -> do
      BS.hPut out "caf\xc3\xa9 caf\xc3"
      hClose out
      readLog path `shouldReturn` "caf\xe9 caf\xfffd"
      readLog (path <> ".none") `shouldReturn` ""

  it "cuts a step's time limit to what is left of the session, and starts no step after its end" $ do
    let end = posixSecondsToUTCTime 1800000000
    stepSeconds end (addUTCTime (-3600) end) 900 `shouldBe` Just 900
    stepSeconds end (addUTCTime (-90.5) end) 900 `shouldBe` Just 91
    stepSeconds end end 900 `shouldBe` Nothing
    stepSeconds end (addUTCTime 1 end) 900 `shouldBe` Nothing

  describe "inTime" $
    it "runs a step with the seconds it may take, and gives the reason instead of running it once the session has ended" $ do
      now <- getCurrentTime
      let given end = inTime end 900 "the review's run window ended" (pure . Right)
      given (addUTCTime 3600 now) `shouldReturn` Right 900
      given now `shouldReturn` Left "the review's run window ended"

  it "kills a command that does not end when it is asked to" $ do
    let deaf = (proc "sh" ["-c", "trap '' TERM; echo ready; while :; do sleep 1; done"]){std_out = CreatePipe}
    withCreateProcess deaf $ \_ out _ process -> do
      mapM_ hGetLine out
      timeout 20_000_000 (endOrKill 1 "run" process) `shouldReturn` Just ()
      getProcessExitCode process `shouldReturn` Just (ExitFailure (-9))

  it "asks a docker command to end at its time limit, says that the limit ended it, and keeps what it printed" $
    withSystemTempDirectory "docker" $ \dir -> do
      BS.writeFile (dir </> "docker") "#!/bin/sh\necho \"docker $1\"\nexec sleep 60\n"
      setFileMode (dir </> "docker") 0o755
      path <- getEnv "PATH"
      -- within 20 seconds, so by the request to end: a kill comes only 30 seconds after it
      ended <- withVariable "PATH" (dir <> ":" <> path) (timeout 20_000_000 (runDockerCapped 100 [] ["run"] 1 (dir </> "log")))
      ended `shouldBe` Just (Just 124, True)
      readLog (dir </> "log") `shouldReturn` "docker run\n"

  it "lets only gVisor's runtimes run delivered code" $ do
    runtimeRefusal "runsc" `shouldBe` Nothing
    runtimeRefusal "runsc-dfr-kvm" `shouldBe` Nothing
    runtimeRefusal "runc" `shouldNotBe` Nothing

  it "runs under the gVisor runtime without privileges" $ do
    let args = argsOf Fetch
    args `shouldSatisfy` hasPair "--runtime" "runsc"
    args `shouldSatisfy` hasPair "--cap-drop" "ALL"
    args `shouldSatisfy` hasPair "--security-opt" "no-new-privileges"
    args `shouldSatisfy` hasPair "--user" "1000:1000"
    args `shouldSatisfy` elem "--read-only"
    args `shouldSatisfy` notElem "--privileged"

  it "holds the container to the limits of the review" $ do
    let args = argsOf Fetch
    args `shouldSatisfy` hasPair "--memory" "8g"
    args `shouldSatisfy` hasPair "--memory-swap" "8g"
    args `shouldSatisfy` hasPair "--cpus" "4"
    args `shouldSatisfy` hasPair "--pids-limit" "4096"

  it "tells every phase how many processors the container may use, for a tool that would count the machine's" $
    map argsOf [Fetch, Packages, Test] `shouldSatisfy` all (hasPair "-e" "DFR_CPUS=4")

  describe "phaseName" $
    it "names the containers of a run" $
      map phaseName [Fetch, Packages, Test] `shouldBe` ["fetch", "packages", "test"]

  it "puts the container in the slice that caps all runs" $
    argsOf Test `shouldSatisfy` hasPair "--cgroup-parent" "dfreview.slice"

  it "labels the container so that the reaper can find it" $ do
    let args = argsOf Test
    args `shouldSatisfy` hasPair "--label" "dfreview.session=s0123456789ab"
    args `shouldSatisfy` hasPair "--label" "dfreview.deadline=1800000000"
    args `shouldSatisfy` hasPair "--label" "dfreview.role=test"

  it "fetches on the proxy network of the session" $
    valueAfter (argsOf Fetch) "--network" `shouldBe` Just "dfr-sbx-session"

  it "tests with no network when the run has no LocalNet" $
    valueAfter (argsOf Test) "--network" `shouldBe` Just "none"

  it "tests on the LocalNet network when the run has one, with the names of its hosts, and builds the run's packages without either" $ do
    valueAfter (onLocalnet Test) "--network" `shouldBe` Just "dfr-ln-session"
    onLocalnet Test `shouldSatisfy` hasPair "--add-host" "canton:10.233.4.11"
    valueAfter (onLocalnet Packages) "--network" `shouldBe` Just "none"
    onLocalnet Packages `shouldSatisfy` notElem "--add-host"

  it "mounts the LocalNet folder read-only in phase 2 only, and names its env file" $ do
    let withDir phase = containerArgs limits container{containerPhase = phase, containerNetwork = network{networkTest = "dfr-sbx-session-ln", networkLocalnetDir = Just "/s/localnet/run"}}
    withDir Test `shouldSatisfy` hasPair "-v" "/s/localnet/run:/dfr/localnet:ro"
    withDir Test `shouldSatisfy` hasPair "-e" "LOCALNET_ENV_FILE=/dfr/localnet/localnet.env"
    map withDir [Fetch, Packages] `shouldSatisfy` all (notElem "/s/localnet/run:/dfr/localnet:ro")

  it "points phase 1's tools at the session's proxy, and tells those of the later phases that there is no network" $ do
    argsOf Fetch `shouldSatisfy` hasPair "-e" ("HTTPS_PROXY=" <> T.unpack proxyUrl)
    argsOf Fetch `shouldSatisfy` hasPair "-e" ("https_proxy=" <> T.unpack proxyUrl)
    map argsOf [Packages, Test] `shouldSatisfy` all (hasPair "-e" "CARGO_NET_OFFLINE=true")
    map argsOf [Packages, Test] `shouldSatisfy` all (not . any (T.isInfixOf "PROXY=http" . T.pack))

  it "tells Node's own fetch to use the proxy in phase 1, so that corepack can download pnpm" $ do
    argsOf Fetch `shouldSatisfy` hasPair "-e" "NODE_USE_ENV_PROXY=1"
    argsOf Test `shouldSatisfy` notElem "NODE_USE_ENV_PROXY=1"

  it "lets Yarn 2 and later fetch through the proxy, and keeps one Yarn cache in the run's folder for both phases" $ do
    argsOf Fetch `shouldSatisfy` hasPair "-e" ("YARN_HTTPS_PROXY=" <> T.unpack proxyUrl)
    argsOf Fetch `shouldSatisfy` hasPair "-e" "YARN_CACHE_FOLDER=/w/yarn-cache"
    argsOf Test `shouldSatisfy` hasPair "-e" "YARN_CACHE_FOLDER=/w/yarn-cache"
    argsOf Test `shouldSatisfy` hasPair "-e" "YARN_ENABLE_GLOBAL_CACHE=false"
    argsOf Test `shouldSatisfy` hasPair "-e" "YARN_IGNORE_PATH=1"

  it "has Yarn send no telemetry, whose host is not an approved package source" $
    argsOf Fetch `shouldSatisfy` hasPair "-e" "YARN_ENABLE_TELEMETRY=0"

  it "has git read both forms of GitHub's ssh address as https in phase 1 only, and cargo fetch with git there" $ do
    let variables =
          [ "GIT_CONFIG_COUNT=2"
          , "GIT_CONFIG_KEY_0=url.https://github.com/.insteadOf"
          , "GIT_CONFIG_VALUE_0=ssh://git@github.com/"
          , "GIT_CONFIG_KEY_1=url.https://github.com/.insteadOf"
          , "GIT_CONFIG_VALUE_1=git@github.com:"
          , "CARGO_NET_GIT_FETCH_WITH_CLI=true"
          ]
    filter (\variable -> hasPair "-e" variable (argsOf Fetch)) variables `shouldBe` variables
    filter (`elem` argsOf Test) variables `shouldBe` []

  it "lets corepack run the package manager the plan picked, and leave package.json as it was delivered" $ do
    argsOf Fetch `shouldSatisfy` hasPair "-e" "COREPACK_ENABLE_STRICT=0"
    argsOf Fetch `shouldSatisfy` hasPair "-e" "COREPACK_ENABLE_AUTO_PIN=0"

  it "makes a session's network internal, with no host address on its bridge" $ do
    let args =
          networkCreateArgs
            labels
            InternalNetwork
              { internalName = "dfr-sbx-s0123456789ab"
              , internalBridge = "dfr-sbx-4"
              , internalSubnet = "10.231.4.0/24"
              , internalIpRange = Nothing
              , internalRole = "session"
              }
    args `shouldSatisfy` elem "--internal"
    args `shouldSatisfy` hasPair "--subnet" "10.231.4.0/24"
    args `shouldSatisfy` hasPair "--opt" "com.docker.network.bridge.name=dfr-sbx-4"
    args `shouldSatisfy` hasPair "--opt" "com.docker.network.bridge.inhibit_ipv4=true"
    args `shouldSatisfy` hasPair "--label" "dfreview.session=s0123456789ab"
    last args `shouldBe` "dfr-sbx-s0123456789ab"
    args `shouldSatisfy` notElem "--ip-range"

  it "keeps the low addresses of a LocalNet run network for LocalNet's services" $ do
    let args =
          networkCreateArgs
            labels
            InternalNetwork
              { internalName = "dfr-sbx-s0123456789ab-ln"
              , internalBridge = "dfrlr4"
              , internalSubnet = "10.233.4.0/24"
              , internalIpRange = Just "10.233.4.128/25"
              , internalRole = "localnet-run"
              }
    args `shouldSatisfy` hasPair "--ip-range" "10.233.4.128/25"
    args `shouldSatisfy` elem "--internal"

limits :: ContainerLimits
limits = ContainerLimits{containerCpus = 4, containerMemoryGiB = 8, containerPids = 4096, containerTmpGiB = 2, containerLogMiB = 50}

labels :: Labels
labels = Labels{labelsSession = "s0123456789ab", labelsDeadline = posixSecondsToUTCTime 1800000000}

container :: Container
container =
  Container
    { containerName = "dfr-sbx-s0123456789ab-a1-fetch"
    , containerImage = "sha256:run"
    , containerRuntime = "runsc"
    , containerLabels = labels
    , containerDir = "/tmp/a1"
    , containerPhase = Fetch
    , containerCommand = "true"
    , containerNetwork = network
    }

proxyUrl :: Text
proxyUrl = "http://10.231.4.2:3128"

network :: NetworkPlan
network =
  NetworkPlan
    { networkFetch = "dfr-sbx-session"
    , networkTest = ""
    , networkProxyUrl = proxyUrl
    , networkHosts = []
    , networkLocalnetDir = Nothing
    }

-- | The argument that follows the first occurrence of a flag.
valueAfter :: [String] -> String -> Maybe String
valueAfter args wanted = case dropWhile (/= wanted) args of
  _ : value : _ -> Just value
  _ -> Nothing

-- | Whether a flag is somewhere followed directly by the value.
hasPair :: String -> String -> [String] -> Bool
hasPair flag value args = (flag, value) `elem` zip args (drop 1 args)
