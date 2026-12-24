-- | What a session does on a stand-in for Docker: which runs it starts,
-- on which LocalNet, why a run does not start, which hosts a failed
-- fetch names, and that it removes every container, network and LocalNet
-- it made, also when a step fails or throws. The stand-in answers in
-- the forms of Docker and of LocalNet's probe and provisioning scripts,
-- unless a rule of the example says otherwise.
module Dfreview.Sandbox.SessionSpec (spec) where

import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.Containers.ListUtils (nubOrd)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf, isSuffixOf, (\\))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (addUTCTime, getCurrentTime)
import Dfreview.Config.Limits (ContainerLimits (..), TestLimits (..))
import Dfreview.Environment (withVariable)
import Dfreview.Process (Cmd (..))
import Dfreview.Sandbox.Docker (Commands (..))
import Dfreview.Sandbox.Images (Images (..))
import Dfreview.Sandbox.Localnet.Tree (imagesFile, pinsDir, sumsFile, treeDir, treeSums)
import Dfreview.Sandbox.Names (sessionNetwork, sessionTag)
import Dfreview.Sandbox.Proxy (HostGroups (..))
import Dfreview.Sandbox.Session (SessionConfig (..), runSession)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Sandbox (Network (..), PlannedRun (..), RunRecord (..))
import System.Directory (createDirectoryIfMissing)
import System.Environment (getEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import Test.Hspec

spec :: Spec
spec = around inFolder $ describe "Dfreview.Sandbox.Session" $ do
  it "runs both phases of each run and removes every container and network it made" $ \dir -> do
    (records, calls) <- session dir [] [planned "a1" Nothing, planned "a2" Nothing]
    map recordStatus records `shouldBe` [Pass, Pass]
    started calls `shouldBe` ["a1-fetch", "a1-test", "a2-fetch", "a2-test"]
    leftOver calls `shouldBe` []

  it "runs nothing when Docker refuses the five subnets it is asked for, and says so for each run" $ \dir -> do
    let overlap = "Error response from daemon: invalid pool request: Pool overlaps with other one on this address space"
        why = "not run: the session's network could not be created"
    (records, calls) <- session dir [on ["docker", "network", "create"] (answer 1 overlap)] [planned "a1" Nothing, planned "a2" Nothing]
    unstarted records `shouldBe` [("a1", why), ("a2", why)]
    length (filter (["docker", "network", "create"] `isPrefixOf`) calls) `shouldBe` 5
    started calls `shouldBe` []
    leftOver calls `shouldBe` []

  it "starts no phase 2 after a fetch that failed, and goes on with the next run" $ \dir -> do
    (records, calls) <- session dir [container "-a1-fetch" (answer 101 cargoFetchFailed)] [planned "a1" Nothing, planned "a2" Nothing]
    map recordStatus records `shouldBe` [Unverified, Pass]
    map recordExit records `shouldBe` [Just 101, Just 0]
    started calls `shouldBe` ["a1-fetch", "a2-fetch", "a2-test"]
    leftOver calls `shouldBe` []

  it "names in each failed fetch only the hosts the proxy refused during it" $ \dir -> do
    accessLog <- newIORef ""
    let denied host = "1766432861.007 10.231.129.3 CONNECT " <> host <> ":443 403 TCP_DENIED 3851 118 0 - - -\n"
        failing suffix host = container suffix (modifyIORef' accessLog (<> denied host) *> answer 1 cargoFetchFailed)
        needed host = "the fetch needed " <> host <> ", which is not an approved package source"
        rules = [on ["docker", "exec"] (answer 0 =<< readIORef accessLog), failing "-a1-fetch" "evil.example.com", failing "-a2-fetch" "other.example.net"]
    (records, _) <- session dir rules [planned "a1" Nothing, planned "a2" Nothing]
    map recordDetail records `shouldBe` [needed "evil.example.com", needed "other.example.net"]

  it "removes the run's container, the proxy and the network when a run throws" $ \dir -> do
    (commands, calls) <- standIn (container "-a1-test" (ioError (userError "the host's disk is full")) : healthy)
    config <- sessionIn dir
    runSession commands config [planned "a1" Nothing, planned "a2" Nothing] `shouldThrow` anyIOException
    ran <- calls
    started ran `shouldBe` ["a1-fetch", "a1-test"]
    leftOver ran `shouldBe` []

  it "asks Docker nothing about a container whose command and build step ended with 0, or that reached its time limit" $ \dir -> do
    (_, calls) <- session dir [container "-a1-test" (answer 0 "[dfreview] build exited 0\n# pass 3\n# fail 0\n"), container "-a2-test" (answer 124 "")] [planned "a1" Nothing, planned "a2" Nothing]
    filter (["docker", "container", "inspect"] `isPrefixOf`) calls `shouldBe` []

  it "says that a run used all its memory when Docker killed a process of it for that, also when the run ended with 0 and when an unfinished colour code stands before the line on its build" $ \dir -> do
    let buildKilled = "[dfreview] build exited 137\n# pass 3\n# fail 0\n"
    (records, _) <- session dir [inspected "-test" (answer 0 "2026-12-12T17:21:40.505771366Z true"), container "-a1-test" (answer 137 ""), container "-a2-test" (answer 0 buildKilled), container "-a3-test" (answer 0 ("\ESC[" <> buildKilled))] [planned "a1" Nothing, planned "a2" Nothing, planned "a3" Nothing]
    map recordDetail records `shouldBe` replicate 3 "the run was stopped when it used all the memory one container has"

  it "does not blame the memory for a run that failed when Docker killed no process of its container, or does not answer about it" $ \dir -> do
    (records, _) <- session dir [container "-test" (answer 1 "error: boom"), inspected "-a2-test" (answer 1 "")] [planned "a1" Nothing, planned "a2" Nothing]
    map recordDetail records `shouldBe` replicate 2 "the run's command did not end cleanly, for a reason the log does not show: error: boom"

  it "says why Docker did not create a run's container, and goes on with the next run" $ \dir -> do
    let refused = "docker: Error response from daemon: pull access denied for sha256, repository does not exist."
    (records, calls) <- session dir [container "-a1-fetch" (answer 125 refused), inspected "-a1-fetch" (answer 1 "")] [planned "a1" Nothing, planned "a2" Nothing]
    unstarted records `shouldBe` [("a1", "not run: docker could not start its container: " <> refused)]
    started calls `shouldBe` ["a1-fetch", "a2-fetch", "a2-test"]
    leftOver calls `shouldBe` []

  describe "with a LocalNet" $ do
    let runs = [planned "a1" Nothing, planned "a2" (Just "0.9.3")]
        withoutLocalnet why = [("a2", "not run: its LocalNet 0.9.3 could not be used: " <> why)]

    it "probes and provisions LocalNet before the runs, runs on it the run that asked for it, and takes it down" $ \dir -> do
      (records, calls) <- session dir [] runs
      map recordStatus records `shouldBe` [Pass, Pass]
      map recordNetwork records `shouldBe` [Offline, Localnet]
      started calls `shouldBe` ["ln-probe", "ln-provision", "a1-fetch", "a1-test", "a2-fetch", "a2-test"]
      leftOver calls `shouldBe` []

    it "starts no LocalNet from a compose tree that differs from its pins, and runs the other runs" $ \dir -> do
      TIO.writeFile (treeDir (dir </> "bundle") "0.9.3" </> "compose.yaml") "services: {evil: {}}\n"
      (records, calls) <- session dir [] runs
      unstarted records `shouldBe` withoutLocalnet "the compose tree of LocalNet 0.9.3 on this host is not the pinned one"
      started calls `shouldBe` ["a1-fetch", "a1-test"]
      filter (["docker", "compose"] `isPrefixOf`) calls `shouldBe` []
      leftOver calls `shouldBe` []

    it "takes LocalNet down when compose does not bring it up, and quotes compose's error" $ \dir -> do
      let unhealthy = "dependency failed to start: container dfr-ln-sd44066b319cb-canton-1 is unhealthy"
      (records, calls) <- session dir [composeUp (answer 1 unhealthy)] runs
      unstarted records `shouldBe` withoutLocalnet ("docker compose did not bring it up: " <> unhealthy)
      started calls `shouldBe` ["a1-fetch", "a1-test"]
      leftOver calls `shouldBe` []

    it "runs nothing on a LocalNet whose network gives the host an address, and takes it down" $ \dir -> do
      (records, calls) <- session dir [on ["docker", "network", "inspect"] (answer 0 "true")] runs
      unstarted records `shouldBe` withoutLocalnet "the network dfr-ln-sd44066b319cb is not internal with no host address on its bridge"
      started calls `shouldBe` ["a1-fetch", "a1-test"]
      leftOver calls `shouldBe` []

    it "runs nothing on a LocalNet whose Postgres has no address for the probe to check, and takes it down" $ \dir -> do
      (records, calls) <- session dir [on ["docker", "inspect", "-f"] (answer 1 "")] runs
      unstarted records `shouldBe` withoutLocalnet "the address of LocalNet's Postgres could not be read"
      started calls `shouldBe` ["a1-fetch", "a1-test"]
      leftOver calls `shouldBe` []

    it "runs nothing on a LocalNet whose probe failed a check, and takes it down" $ \dir -> do
      (records, calls) <- session dir [container "-ln-probe" (answer 1 probeFailed)] runs
      unstarted records `shouldBe` withoutLocalnet "the probe from the run network failed: postgres-by-address expected=blocked got=reach tcp 10.232.129.6:5432 rc=0"
      started calls `shouldBe` ["ln-probe", "a1-fetch", "a1-test"]
      leftOver calls `shouldBe` []

    it "runs nothing on a LocalNet whose provisioning failed, and takes it down" $ \dir -> do
      (records, calls) <- session dir [container "-ln-provision" (answer 1 provisionFailed)] runs
      unstarted records `shouldBe` withoutLocalnet "provisioning failed: onboarding alice"
      started calls `shouldBe` ["ln-probe", "ln-provision", "a1-fetch", "a1-test"]
      leftOver calls `shouldBe` []

-- | Run an example in a folder of its own, which holds the bot's pins of
-- LocalNet 0.9.3 in @repo@ and a pulled compose tree that matches them in
-- @bundle@, where the session looks for LocalNet's trees. The session runs
-- under @runsc@, whatever runtime the caller's environment names, and the
-- commands of its disk find stand-ins that exit 0 first on the @PATH@, so
-- that it mounts nothing even when run as root.
inFolder :: (FilePath -> IO ()) -> IO ()
inFolder body =
  withSystemTempDirectory "dfreview-session" $ \dir -> do
    let pins = pinsDir (dir </> "repo")
        tree = treeDir (dir </> "bundle") "0.9.3"
        bin = dir </> "bin"
    createDirectoryIfMissing True (pins </> "0.9.3")
    createDirectoryIfMissing True tree
    createDirectoryIfMissing True bin
    forM_ ["probe.sh", "provision.sh", "forwarders.sh"] $ \script -> TIO.writeFile (pins </> script) "#!/bin/sh\n"
    forM_ ["fallocate", "mkfs.ext4", "mount", "findmnt", "umount"] $ \program -> do
      TIO.writeFile (bin </> program) "#!/bin/sh\n"
      setFileMode (bin </> program) 0o755
    TIO.writeFile (tree </> "compose.yaml") "services: {}\n"
    TIO.writeFile (imagesFile pins "0.9.3") "services: {}\n"
    TIO.writeFile (sumsFile pins "0.9.3") =<< treeSums tree
    path <- getEnv "PATH"
    withVariable "PATH" (bin <> ":" <> path) $
      withVariable "DFREVIEW_RUNTIME" "runsc" (withVariable "DFREVIEW_LOCALNET_DIR" (dir </> "bundle") (body dir))

-- | Run a session of these runs on the stand-in, with the example's rules
-- before those of a healthy host: the runs' records, and every command
-- the session ran.
session :: FilePath -> [Rule] -> [PlannedRun] -> IO ([RunRecord], [[String]])
session dir rules runs = do
  (commands, calls) <- standIn (rules <> healthy)
  config <- sessionIn dir
  records <- runSession commands config runs
  ran <- calls
  pure (records, ran)

-- | A session of review 554, in a folder of its own, with an hour left
-- before the review's deadline.
sessionIn :: FilePath -> IO SessionConfig
sessionIn dir = do
  now <- getCurrentTime
  pure
    SessionConfig
      { sessionId = sessionName
      , sessionDir = dir </> "session"
      , sessionLimits = limits
      , sessionDeadline = addUTCTime 3600 now
      , sessionImages = Images{imagesRun = "sha256:run", imagesProxy = "sha256:proxy"}
      , sessionLogDir = dir </> "logs"
      , sessionHostGroups = HostGroups (Map.fromList [("source", ["github.com"]), ("rust", ["index.crates.io", "static.crates.io"])])
      , sessionRepository = dir </> "repo"
      }

-- | The id of a session of review 554. Its subnets are numbered 129, so
-- the Postgres address in the probe's lines is this session's own.
sessionName :: Text
sessionName = "554-1797095913-1"

limits :: TestLimits
limits =
  TestLimits
    { testMinutesPerReview = 60
    , testMinutesPerStep = 15
    , testPlannedRuns = 8
    , testAgentRuns = 4
    , testContainer = ContainerLimits{containerCpus = 4, containerMemoryGiB = 8, containerPids = 4096, containerTmpGiB = 2, containerLogMiB = 50}
    , testDiskGiB = 30
    }

-- | A run of a Rust repository, on the LocalNet of the given version.
planned :: Text -> Maybe Text -> PlannedRun
planned ident localnet =
  PlannedRun
    { plannedId = ident
    , plannedRepo = "example/repo"
    , plannedSha = "0123456789abcdef0123456789abcdef01234567"
    , plannedCommand = "cargo test"
    , plannedFetch = "cargo fetch"
    , plannedTest = "cargo test --offline --workspace -- --show-output"
    , plannedSources = ["source", "rust"]
    , plannedLocalnet = localnet
    , plannedSkip = Nothing
    }

-- | The runs that never started, each with the reason its record gives.
unstarted :: [RunRecord] -> [(Text, Text)]
unstarted records = [(recordId record, recordDetail record) | record <- records, isNothing (recordLog record)]

-- | The containers the session ran with @docker run@, in order, by the
-- part of their names after the session's own: @a1-fetch@, @ln-probe@.
started :: [[String]] -> [String]
started calls = [drop (length prefix) name | "docker" : "run" : "--name" : name : _ <- calls]
  where
    prefix = T.unpack (sessionNetwork (sessionTag sessionName)) <> "-"

-- | What the session made, or tried to make, and did not remove: each
-- network, container and LocalNet, by kind and name.
leftOver :: [[String]] -> [(String, String)]
leftOver calls = nubOrd (mapMaybe made calls) \\ mapMaybe removed calls
  where
    made = \case
      "docker" : "network" : "create" : args | name : _ <- reverse args -> Just ("network", name)
      "docker" : verb : "--name" : name : _ | verb == "run" || verb == "create" -> Just ("container", name)
      "docker" : "compose" : "-p" : project : args | "up" `elem` args -> Just ("compose", project)
      _ -> Nothing
    removed = \case
      ["docker", "network", "rm", "-f", name] -> Just ("network", name)
      ["docker", "rm", "--force", "--volumes", name] -> Just ("container", name)
      ["docker", "compose", "-p", project, "down", "-v"] -> Just ("compose", project)
      _ -> Nothing

-- The stand-in -------------------------------------------------------------

-- | How a command ended, as the stand-in answers it.
data Answer = Answer
  { answerExit :: Int
  , answerOut :: Text
  -- ^ What it printed.
  }

-- | A command that exited with this code after printing this.
answer :: Int -> Text -> IO Answer
answer code out = pure Answer{answerExit = code, answerOut = out}

-- | The answer to a command, by the words of its command line, when the
-- rule knows the command.
type Rule = [String] -> Maybe (IO Answer)

-- | Answer each command that starts with these words.
on :: [String] -> IO Answer -> Rule
on start reply command
  | start `isPrefixOf` command = Just reply
  | otherwise = Nothing

-- | Answer the @docker run@ of each container whose name ends with this.
container :: String -> IO Answer -> Rule
container suffix reply = \case
  "docker" : "run" : "--name" : name : _ | suffix `isSuffixOf` name -> Just reply
  _ -> Nothing

-- | Answer @docker container inspect@ of each container whose name ends
-- with this.
inspected :: String -> IO Answer -> Rule
inspected suffix reply = \case
  ["docker", "container", "inspect", "--format", _, name] | suffix `isSuffixOf` name -> Just reply
  _ -> Nothing

-- | Answer @docker compose up@.
composeUp :: IO Answer -> Rule
composeUp reply = \case
  "docker" : "compose" : args | "up" `elem` args -> Just reply
  _ -> Nothing

-- | Docker and the host's other commands, played by rules: the first rule
-- that knows a command answers it, and a command that no rule knows exits
-- 0 and prints nothing. The second result gives every command so far,
-- oldest first.
standIn :: [Rule] -> IO (Commands, IO [[String]])
standIn rules = do
  calls <- newIORef []
  let reply command = do
        modifyIORef' calls (command :)
        fromMaybe (answer 0 "") (listToMaybe (mapMaybe ($ command) rules))
      docker _ _ args _ logFile = do
        said <- reply ("docker" : args)
        BS.writeFile logFile (TE.encodeUtf8 (answerOut said))
        -- 124 is what a docker command that its time limit ended gives
        pure (Just (answerExit said), answerExit said == 124)
      printed (Cmd program args) = do
        said <- reply (program : args)
        pure (if answerExit said == 0 then Just (T.strip (answerOut said)) else Nothing)
  pure (Commands{commandsDocker = docker, commandsOutput = printed}, reverse <$> readIORef calls)

-- | A host where everything works: Docker answers in its own form, and
-- LocalNet's probe and provisioning print what they print when every
-- step passes.
healthy :: [Rule]
healthy =
  [ on ["docker", "container", "inspect"] (answer 0 "2026-12-12T17:21:40.505771366Z false")
  , on ["docker", "network", "inspect"] (answer 0 "true true")
  , on ["docker", "ps", "-q"] (answer 0 "3f2a1b0c9d8e")
  , on ["docker", "inspect", "-f"] (answer 0 "10.232.129.6")
  , on ["ip", "-4", "route", "get"] (answer 0 "1.1.1.1 via 192.0.2.1 dev eth0 src 192.0.2.10 uid 0\n    cache")
  , container "-ln-probe" (answer 0 probed)
  , container "-ln-provision" (answer 0 provisioned)
  , container "-fetch" (answer 0 "SHA=0123456789abcdef0123456789abcdef01234567\n")
  , container "-test" (answer 0 cargoPassed)
  ]

-- | Lines of what LocalNet's probe prints when every check passes.
probed :: Text
probed =
  T.unlines
    [ "ok json-api-3975 expected=reach got=reach 200"
    , "ok scan-5012 expected=reach got=reach 200"
    , "ok postgres-by-address expected=blocked got=blocked tcp 10.232.129.6:5432 rc=1 bash: connect: Network is unreachable bash: line 1: /dev/tcp/10.232.129.6/5432: Network is unreachable"
    , "ok internet-name expected=blocked got=blocked curl: (6) Could not resolve host: github.com 000"
    , "probe done, failures=0"
    ]

-- | The probe's output when Postgres answered on the run network.
probeFailed :: Text
probeFailed =
  T.unlines
    [ "ok json-api-3975 expected=reach got=reach 200"
    , "FAIL postgres-by-address expected=blocked got=reach tcp 10.232.129.6:5432 rc=0"
    , "probe done, failures=1"
    ]

-- | Lines of what provisioning prints when it made every party: the
-- parties and the synchronizer, a try that LocalNet refused, and its end.
provisioned :: Text
provisioned =
  T.unlines
    [ "party dso DSO::12202f6846e805a6043f4f826b9ab35056ea52de202c621eaadf8b80b53801571017"
    , "party app_provider app_provider_localnet-localparty-1::12208744e08e25e9892be33c59c5a9e008cb3aca21d1ace4a890ab750657f0b8680f"
    , "party app_user app_user_localnet-localparty-1::1220f51b1b91cfcc8c324e1b0b156663ff04c685074472d7a45091e299e47230b7d2"
    , "party sv sv::1220e48ce7df1371dd3b4ef7d1b843512c68c2ed54f97b33615a828cc968bd035d67"
    , "synchronizer global-domain::12202f6846e805a6043f4f826b9ab35056ea52de202c621eaadf8b80b53801571017"
    , "try 1 onboarding alice failed at 17:24:07.960"
    , "party alice alice::12208744e08e25e9892be33c59c5a9e008cb3aca21d1ace4a890ab750657f0b8680f"
    , "party bob bob::1220f51b1b91cfcc8c324e1b0b156663ff04c685074472d7a45091e299e47230b7d2"
    , "party carol carol::12208744e08e25e9892be33c59c5a9e008cb3aca21d1ace4a890ab750657f0b8680f"
    , "done 27.01 s"
    ]

-- | Provisioning whose tries of an onboarding all failed.
provisionFailed :: Text
provisionFailed =
  T.unlines
    [ "party dso DSO::12202f6846e805a6043f4f826b9ab35056ea52de202c621eaadf8b80b53801571017"
    , "try 1 onboarding alice failed at 17:24:07.960"
    , "failed onboarding alice"
    ]

-- | What phase 1 of a Rust run printed when the crates could not be
-- fetched through the proxy.
cargoFetchFailed :: Text
cargoFetchFailed =
  T.unlines
    [ "SHA=0123456789abcdef0123456789abcdef01234567"
    , "    Updating crates.io index"
    , "warning: spurious network error (3 tries remaining): [35] SSL connect error (TLS connect error)"
    , "error: failed to get `serde` as a dependency of package `widget v0.1.0 (/w/src)`"
    ]

-- | What phase 2 of a Rust run printed when its three tests passed.
cargoPassed :: Text
cargoPassed =
  T.unlines
    [ "running 3 tests"
    , "test result: ok. 3 passed; 0 failed; 0 ignored; 0 measured; 0 filtered out; finished in 0.01s"
    , "[dfreview] /tmp has 524288 of 524288 blocks free"
    ]
