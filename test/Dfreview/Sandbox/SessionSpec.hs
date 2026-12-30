-- | What a session does on a stand-in for Docker: which runs it starts,
-- on which LocalNet, why a run does not start, how it kills a container
-- that outlives its time limit, which hosts its proxy refused, when it asks
-- how full its disk is, and that it removes every container, network,
-- LocalNet and run's folder it made, also when a step fails or throws. The
-- stand-in answers in the forms of Docker, Squid and LocalNet's probe and
-- provisioning scripts, unless a rule of the example says otherwise.
module Dfreview.Sandbox.SessionSpec (spec, cantonWas, cargoStopped, planned, sessionIn, standIn) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, readMVar, tryPutMVar)
import Control.Monad (forM_, when)
import Data.ByteString qualified as BS
import Data.Containers.ListUtils (nubOrd)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf, isSuffixOf, tails, (\\))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Dfreview.Config.Limits (TestLimits (..), minutesAfter)
import Dfreview.Environment (withVariable)
import Dfreview.Process (Cmd (..))
import Dfreview.Sandbox.Disk (mountPoint)
import Dfreview.Sandbox.Docker (Commands (..))
import Dfreview.Sandbox.Images (Images (..))
import Dfreview.Sandbox.Localnet.Tree (imagesFile, pinsDir, sumsFile, treeDir, treeSums)
import Dfreview.Sandbox.Names (localnetProject, localnetRunNetwork, sessionNetwork, sessionTag)
import Dfreview.Sandbox.PlanSpec (limits)
import Dfreview.Sandbox.Proxy (HostGroups (..))
import Dfreview.Sandbox.Session (SessionConfig (..), runSession, sessionEnd)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Sandbox (LogFile (..), Network (..), PlannedRun (..), Rerun (..), RunRecord (..))
import System.Directory (createDirectoryIfMissing, doesPathExist)
import System.Environment (getEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus, intersectFileModes, otherWriteMode, setFileMode)
import System.Timeout (timeout)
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

  it "starts no phase 2 after a fetch that failed, records the network of that fetch, and goes on with the next run" $ \dir -> do
    (records, calls) <- session dir [container "-a1-fetch" (answer 101 cargoFetchFailed)] [planned "a1" Nothing, planned "a2" Nothing]
    map recordStatus records `shouldBe` [Unverified, Pass]
    map recordExit records `shouldBe` [Just 101, Just 0]
    map recordNetwork records `shouldBe` [PackageSources, Offline]
    started calls `shouldBe` ["a1-fetch", "a2-fetch", "a2-test"]
    leftOver calls `shouldBe` []

  it "builds the packages of a run in a step between its phases, with no network, keeps its output in the log, and runs phase 2 whatever became of it" $ \dir -> do
    let withPackages = (planned "a1" Nothing){plannedPackages = "cabal build all --only-dependencies"}
        networksOf calls = [network | "docker" : "run" : rest <- calls, "--network" : network : _ <- tails rest]
    (records, calls) <- session dir [container "-a1-packages" (answer 1 "• Failed to build lens-5.3")] [withPackages]
    map recordStatus records `shouldBe` [Pass]
    started calls `shouldBe` ["a1-fetch", "a1-packages", "a1-test"]
    drop 1 (networksOf calls) `shouldBe` ["none", "none"]
    started (filter (elem "cabal build all --only-dependencies") calls) `shouldBe` ["a1-packages"]
    logged <- BS.readFile (dir </> "logs" </> "a1.log")
    TE.decodeUtf8 logged `shouldSatisfy` T.isInfixOf "\n• Failed to build lens-5.3\n"
    map (fmap logBytes . recordLog) records `shouldBe` [Just (BS.length logged)]
    leftOver calls `shouldBe` []
    (fetchFailed, callsAfter) <- session dir [container "-a1-fetch" (answer 101 cargoFetchFailed)] [withPackages]
    started callsAfter `shouldBe` ["a1-fetch"]
    map recordExit fetchFailed `shouldBe` [Just 101]

  it "says in a run's log that the build of its packages reached its time limit, or why it did not start" $ \dir -> do
    let withPackages ident = (planned ident Nothing){plannedPackages = "cabal build all --only-dependencies"}
        refused = "docker: Error response from daemon: no space left on device"
        logOf run = TE.decodeUtf8 <$> BS.readFile (dir </> "logs" </> run <> ".log")
    (records, _) <- session dir [container "-a1-packages" (answer 124 "Building lens-5.3"), container "-a2-packages" (answer 125 refused), inspected "-a2-packages" (answer 1 "")] [withPackages "a1", withPackages "a2"]
    map recordStatus records `shouldBe` [Pass, Pass]
    stopped <- logOf "a1"
    stopped `shouldSatisfy` T.isInfixOf "\nBuilding lens-5.3\n[dfreview] the build of the packages reached its time limit\n"
    unbuilt <- logOf "a2"
    unbuilt `shouldSatisfy` T.isInfixOf ("\n[dfreview] the packages were not built in a step of their own: docker could not start its container: " <> refused <> "\n")

  it "starts no phase 2 of a run with no test command, and passes it with the network of its fetch" $ \dir -> do
    (records, calls) <- session dir [] [(planned "a1" Nothing){plannedTest = ""}]
    map recordStatus records `shouldBe` [Pass]
    map recordNetwork records `shouldBe` [PackageSources]
    started calls `shouldBe` ["a1-fetch"]

  it "runs nothing under a container runtime that is not gVisor's, and says so for each run" $ \dir -> do
    (records, calls) <- withVariable "DFREVIEW_RUNTIME" "runc" (session dir [] [planned "a1" Nothing, planned "a2" Nothing])
    let why = "not run: the container runtime runc is not gVisor's, and only gVisor may run delivered code"
    unstarted records `shouldBe` [("a1", why), ("a2", why)]
    calls `shouldBe` []

  it "does not start a run that the plan skips, gives the plan's reason, and goes on with the next run" $ \dir -> do
    (records, calls) <- session dir [] [(planned "a1" Nothing){plannedSkip = Just "at most 4 runs per review"}, planned "a2" Nothing]
    unstarted records `shouldBe` [("a1", "not run: at most 4 runs per review")]
    started calls `shouldBe` ["a2-fetch", "a2-test"]

  it "starts no run after the test environment's minutes for the review, and says so for each run" $ \dir -> do
    let why = "not run: time limit: the review's run window ended before the run could start"
    (records, calls) <- sessionWith (lasting 0) dir [] [planned "a1" Nothing, planned "a2" Nothing]
    unstarted records `shouldBe` [("a1", why), ("a2", why)]
    started calls `shouldBe` []
    leftOver calls `shouldBe` []

  it "lasts its whole hour when it opens 90 minutes or more before the review's deadline, and otherwise until half an hour before that deadline" $ \dir -> do
    config <- sessionIn dir
    let minutesBefore left = minutesAfter (negate left) (sessionDeadline config)
        lasts opened = diffUTCTime (sessionEnd config opened) opened / 60
    map (lasts . minutesBefore) [120, 90, 75, 30] `shouldBe` [60, 60, 45, 0]

  it "starts no test step and no run in the half hour before the review's deadline, though its minutes are not over" $ \dir -> do
    fetched <- newIORef False
    -- the CPU time is read before each step, so its reading after the fetch
    -- holds the test step until the session's end is over
    let rules end =
          [ container "-a1-fetch" (writeIORef fetched True >> answer 0 "")
          , cpuUsed (readIORef fetched >>= (`when` waitUntil end) >> pure 0)
          ]
    (records, calls) <- sessionToDeadline dir rules [planned "a1" Nothing, planned "a2" Nothing]
    unstarted records `shouldBe` [("a1", "not run: its dependencies were fetched, but the review's run window ended before its command could run"), ("a2", "not run: time limit: the review's run window ended before the run could start")]
    started calls `shouldBe` ["a1-fetch"]
    leftOver calls `shouldBe` []

  it "names the end of the session's time when a limit is reached as well" $ \dir -> do
    let both config = config{sessionLimits = limits{testMinutesPerReview = 0, testCpuMinutes = 0}}
    (records, _) <- sessionWith both dir [] [planned "a1" Nothing]
    unstarted records `shouldBe` [("a1", "not run: time limit: the review's run window ended before the run could start")]

  it "starts nothing more once its containers have used up the CPU time of one review, keeps the run that finished, and says why for each run left" $ \dir -> do
    -- the slice's count holds 500 minutes of earlier sessions
    used <- newIORef 500
    let busy minutes suffix out = container suffix (modifyIORef' used (+ minutes) >> answer 0 out)
    stopsInA2 dir [cpuUsed (readIORef used), busy 200 "-a1-test" cargoPassed, busy 40 "-a2-fetch" ""] "240 minutes of CPU time"

  it "starts nothing more once its runs have downloaded what one review may, by the sizes in the proxy's access log" $ \dir -> do
    let downloads bytes suffix = container suffix (proxyWrote "access.log" ("1797968888.465 10.231.77.1 CONNECT static.crates.io:443 200 TCP_TUNNEL " <> bytes <> " 806 48 151.101.194.137 splice static.crates.io\n") (answer 0 ""))
    -- 8 GiB, then 7 GiB
    stopsInA2 dir [downloads "8589934592" "-a1-fetch", downloads "7516192768" "-a2-fetch"] "15 GiB of downloads"

  it "runs a run on a host that does not show the CPU time of its containers" $ \dir ->
    passesWithReadings dir (answer 1 "") (answer 1 "")

  it "runs a run whose CPU time can be read when the session opens and no longer before its steps" $ \dir ->
    passesWithReadings dir (answer 0 "usage_usec 0\n") (answer 1 "")

  it "runs a run whose CPU time can be read before its steps and could not be when the session opened" $ \dir ->
    passesWithReadings dir (answer 1 "") (answer 0 "usage_usec 0\n")

  it "kills a container that still runs half an hour before the review's deadline, and again each second until the kill takes" $ \dir -> do
    gone <- newEmptyMVar
    kills <- newIORef (0 :: Int)
    let hang = container "-a1-fetch" (readMVar gone >> answer 137 "")
        kill = on ["docker", "kill"] $ do
          tries <- atomicModifyIORef' kills (\n -> (n + 1, n + 1))
          if tries < 2
            then answer 1 "Error response from daemon: container is not running"
            else tryPutMVar gone () >> answer 0 ""
    (records, calls) <- inTime (sessionToDeadline dir (const [hang, kill]) [planned "a1" Nothing])
    map recordDetail records `shouldBe` ["the fetch reached its time limit before it ended"]
    killed calls `shouldBe` ["a1-fetch", "a1-fetch"]
    leftOver calls `shouldBe` []

  it "runs nothing when Squid stops instead of starting, and quotes its error for each run" $ \dir -> do
    let stopped = [on ["docker", "start"] (answer 0 ""), on ["docker", "wait"] (answer 0 "1"), on ["docker", "logs"] (answer 0 squidStopped)]
        why = "not run: the proxy did not start with the check of TLS names: 2026/12/22 19:47:41| FATAL: HTTP_port 10.231.78.2:3128 initialization error"
    (records, calls) <- inTime (session dir stopped [planned "a1" Nothing, planned "a2" Nothing])
    unstarted records `shouldBe` [("a1", why), ("a2", why)]
    started calls `shouldBe` []
    leftOver calls `shouldBe` []

  it "runs nothing when Squid has run for 30 seconds without the check of TLS names, and says so for each run" $ \dir -> do
    let withoutCheck = T.replace "SSL bumped " "" squidStarted
        runsOn = [on ["docker", "start"] (proxyWrote "cache.log" withoutCheck (answer 0 "")), on ["docker", "wait"] (answer 124 "")]
        why = "not run: the proxy did not start with the check of TLS names within 30 seconds: no output"
    (records, calls) <- inTime (session dir runsOn [planned "a1" Nothing, planned "a2" Nothing])
    unstarted records `shouldBe` [("a1", why), ("a2", why)]
    started calls `shouldBe` []
    leftOver calls `shouldBe` []

  it "runs nothing when docker does not start the proxy's container, and quotes docker's error for each run" $ \dir -> do
    let refused = "Error response from daemon: network dfr-sbx-egress not found"
        why = "not run: docker could not start the proxy: " <> refused
    (records, calls) <- session dir [on ["docker", "start"] (answer 1 refused)] [planned "a1" Nothing, planned "a2" Nothing]
    unstarted records `shouldBe` [("a1", why), ("a2", why)]
    started calls `shouldBe` []
    leftOver calls `shouldBe` []

  it "does not start the proxy's container when docker cannot connect it to the session's network, and quotes docker's error" $ \dir -> do
    let refused = "Error response from daemon: Address already in use"
    (records, calls) <- session dir [on ["docker", "network", "connect"] (answer 1 refused)] [planned "a1" Nothing]
    unstarted records `shouldBe` [("a1", "not run: docker could not start the proxy: " <> refused)]
    filter (["docker", "start"] `isPrefixOf`) calls `shouldBe` []
    leftOver calls `shouldBe` []

  it "names in each failed fetch only the hosts the proxy refused during it" $ \dir -> do
    let denied host = "1797968888.508 10.231.77.1 CONNECT " <> host <> ":443 200 TCP_DENIED 0 131 28 - bump " <> host <> "\n"
        failing suffix host = container suffix (proxyWrote "access.log" (denied host) (answer 1 cargoFetchFailed))
        refusedIn host = "the step that fetches the dependencies did not end cleanly: error: failed to get `serde` as a dependency of package `widget v0.1.0 (/w/src)`; the proxy refused " <> host
    (records, _) <- session dir [failing "-a1-fetch" "other.example.org", failing "-a2-fetch" "registry.example.org"] [planned "a1" Nothing, planned "a2" Nothing]
    map recordDetail records `shouldBe` map refusedIn ["other.example.org", "registry.example.org"]

  it "removes the run's container, the proxy and the network when a run throws" $ \dir -> do
    (commands, calls) <- standIn (container "-a1-test" (ioError (userError "the host's disk is full")) : healthy)
    config <- sessionIn dir
    runSession commands config [planned "a1" Nothing, planned "a2" Nothing] `shouldThrow` anyIOException
    ran <- calls
    started ran `shouldBe` ["a1-fetch", "a1-test"]
    leftOver ran `shouldBe` []

  it "removes a run's folder when the run ends, before the next one starts, also when the run throws" $ \dir -> do
    there <- newIORef []
    let look reply = doesPathExist (sessionDisk dir </> "a1") >>= \is -> modifyIORef' there (is :) >> reply
        runs = [planned "a1" Nothing, planned "a2" Nothing]
    _ <- session dir [container "-a1-test" (look (answer 0 cargoPassed)), container "-a2-fetch" (look (answer 0 ""))] runs
    session dir [container "-a1-test" (look (ioError (userError "the host's disk is full"))), on ["docker", "network", "rm"] (look (answer 0 ""))] runs `shouldThrow` anyIOException
    reverse <$> readIORef there `shouldReturn` [True, False, True, False]

  it "keeps the result of a run whose folder cannot be removed" $ \dir -> do
    let locked = container "-a1-test" (setFileMode (sessionDisk dir) 0o555 >> answer 0 cargoPassed)
    (records, _) <- session dir [locked] [planned "a1" Nothing]
    map recordStatus records `shouldBe` [Pass]

  it "asks df how full the disk is after a phase that failed, not after one that ended well or reached its time limit, and cannot verify a run that filled it" $ \dir -> do
    let ends = [container "-a1-fetch" (answer 101 cargoFetchFailed), container "-a2-test" (answer 101 cargoFailed), container "-a3-test" (answer 0 cargoFailed), container "-a4-test" (answer 124 "")]
        used what = "the " <> what <> " used all the disk space the test environment gives one review"
    (records, calls) <- session dir (on ["df"] (answer 0 "Use%\n 100%\n") : ends) [planned run Nothing | run <- ["a1", "a2", "a3", "a4"]]
    map recordDetail records `shouldBe` [used "fetch", used "run", used "run", "the run reached its time limit before it ended"]
    filter (["df"] `isPrefixOf`) calls `shouldBe` [["df", "--output=pcent", sessionDisk dir </> run] | run <- ["a1", "a2", "a3"]]

  it "takes a disk that df does not show for one that is not full" $ \dir ->
    forM_ [answer 0 "Use%\n    -\n", answer 1 ""] $ \unread -> do
      (records, _) <- session dir [container "-a1-test" (answer 101 cargoFailed), on ["df"] unread] [planned "a1" Nothing]
      map recordStatus records `shouldBe` [Fail]

  it "asks Docker nothing about a container whose command and build step ended with 0 and whose tests passed, or that reached its time limit" $ \dir -> do
    (_, calls) <- session dir [container "-a1-test" (answer 0 "[dfreview] build exited 0\n# pass 3\n# fail 0\n"), container "-a2-test" (answer 124 "")] [planned "a1" Nothing, planned "a2" Nothing]
    filter (["docker", "container", "inspect"] `isPrefixOf`) calls `shouldBe` []

  it "says that a run used all its memory when Docker killed a process of it for that, also when the run ended with 0 and when an unfinished colour code stands before the line on its build" $ \dir -> do
    let buildKilled = "[dfreview] build exited 137\n# pass 3\n# fail 0\n"
    (records, _) <- session dir [inspected "-test" (answer 0 "2026-12-12T17:21:40.505771366Z true"), container "-a1-test" (answer 137 ""), container "-a2-test" (answer 0 buildKilled), container "-a3-test" (answer 0 ("\ESC[" <> buildKilled))] [planned "a1" Nothing, planned "a2" Nothing, planned "a3" Nothing]
    map recordDetail records `shouldBe` replicate 3 "the run was stopped when it used all the memory one container has"

  it "does not blame the memory for a run that failed when Docker killed no process of its container, or does not answer about it" $ \dir -> do
    (records, _) <- session dir [container "-test" (answer 1 "error: boom"), inspected "-a2-test" (answer 1 "")] [planned "a1" Nothing, planned "a2" Nothing]
    map recordDetail records `shouldBe` replicate 2 "the run's command did not end cleanly: error: boom"

  it "says why it could not make a run's folder, and goes on with the next run" $ \dir -> do
    blockFolder dir "a1"
    (records, calls) <- session dir [] [planned "a1" Nothing, planned "a2" Nothing]
    unstarted records `shouldBe` [("a1", "not run: its folder could not be made: File exists")]
    started calls `shouldBe` ["a2-fetch", "a2-test"]
    leftOver calls `shouldBe` []

  it "says why it could not write a run's log, leaves no part of it, and keeps the results of the runs before and after it" $ \dir -> do
    let logFile = dir </> "logs" </> "a2.log"
    createDirectoryIfMissing True logFile
    (records, _) <- session dir [] [planned "a1" Nothing, planned "a2" Nothing, planned "a3" Nothing]
    map recordStatus records `shouldBe` [Pass, Unverified, Pass]
    unstarted records `shouldBe` [("a2", "not run: its commands ended, but its log could not be written: Is a directory")]
    doesPathExist logFile `shouldReturn` False

  it "says why Docker did not create a run's container, and goes on with the next run" $ \dir -> do
    let refused = "docker: Error response from daemon: pull access denied for sha256, repository does not exist."
    (records, calls) <- session dir [container "-a1-fetch" (answer 125 refused), inspected "-a1-fetch" (answer 1 "")] [planned "a1" Nothing, planned "a2" Nothing]
    unstarted records `shouldBe` [("a1", "not run: docker could not start its container: " <> refused)]
    started calls `shouldBe` ["a1-fetch", "a2-fetch", "a2-test"]
    leftOver calls `shouldBe` []

  describe "with a LocalNet" $ do
    let runs = [planned "a1" Nothing, planned "a2" (Just "0.9.3")]
        withoutLocalnet why = [("a2", "not run: its LocalNet 0.9.3 could not be used: " <> why)]
        own ident = (planned ident Nothing){plannedRerun = Just (RerunOn "0.9.3")}

    it "probes and provisions LocalNet before the runs, runs on it the run that asked for it, and takes it down" $ \dir -> do
      (records, calls) <- session dir [] runs
      map recordStatus records `shouldBe` [Pass, Pass]
      map recordNetwork records `shouldBe` [Offline, Localnet]
      started calls `shouldBe` ["ln-probe", "ln-provision", "a1-fetch", "a1-test", "a2-fetch", "a2-test"]
      leftOver calls `shouldBe` []

    it "fails a test that failed at a name of the LocalNet it ran on, and cannot verify it with no network" $ \dir -> do
      (records, _) <- session dir [container "-test" (answer 101 "failures:\n---- holdings stdout ----\nerror sending request for url (http://scan.localhost:4000/registry/holdings/v1/list)\nfailures:\ntest result: FAILED. 0 passed; 1 failed; 0 ignored")] runs
      map recordStatus records `shouldBe` [Unverified, Fail]

    it "runs no run on it that asked for another Splice version, and names both versions" $ \dir -> do
      (records, calls) <- session dir [] [planned "a1" (Just "0.9.3"), planned "a2" (Just "0.9.4")]
      unstarted records `shouldBe` [("a2", "not run: this review's LocalNet is Splice 0.9.3; this run wants Splice 0.9.4")]
      started calls `shouldBe` ["ln-probe", "ln-provision", "a1-fetch", "a1-test"]
      leftOver calls `shouldBe` []

    it "gives a rerun's place only to a run whose tests lacked a node, while places are left" $ \dir -> do
      let one config = config{sessionReruns = 1}
      (records, _) <- sessionWith one dir [container "-repo-2-test" (answer 101 cargoNeededNode), container "-repo-3-test" (answer 101 cargoNeededNode)] [own "repo-1", own "repo-2", own "repo-3"]
      map recordId records `shouldBe` ["repo-1", "repo-2", "repo-3", "repo-2-localnet"]

    it "runs once more on it, after the other runs, a run of the delivery whose tests lacked a node, and keeps both records" $ \dir -> do
      (records, calls) <- session dir [container "-repo-1-test" (answer 101 cargoNeededNode), container "-repo-2-test" (answer 101 cargoFailed)] [own "repo-1", own "repo-2"]
      map (\record -> (recordId record, recordStatus record, recordNetwork record)) records
        `shouldBe` [("repo-1", Unverified, Offline), ("repo-2", Fail, Offline), ("repo-1-localnet", Pass, Localnet)]
      map recordDetail (drop 2 records)
        `shouldBe` ["the project's own tests passed: 3 passed, 0 of them printed that they skipped their work; a rerun of repo-1, whose tests needed a running service"]
      started calls `shouldBe` ["repo-1-fetch", "repo-1-test", "repo-2-fetch", "repo-2-test", "ln-probe", "ln-provision", "repo-1-localnet-fetch", "repo-1-localnet-test"]
      leftOver calls `shouldBe` []

    it "runs a rerun on the LocalNet that another run asked for, and not one that wants another Splice version" $ \dir -> do
      (records, calls) <- session dir [container "-repo-1-test" (answer 101 cargoNeededNode), container "-repo-2-test" (answer 101 cargoNeededNode)] ([own "repo-1", (own "repo-2"){plannedRerun = Just (RerunOn "0.9.4")}] <> runs)
      unstarted records `shouldBe` [("repo-2-localnet", "not run: this review's LocalNet is Splice 0.9.3; this run wants Splice 0.9.4; a rerun of repo-2, whose tests needed a running service")]
      take 2 (started calls) `shouldBe` ["ln-probe", "ln-provision"]
      drop 10 (started calls) `shouldBe` ["repo-1-localnet-fetch", "repo-1-localnet-test"]
      leftOver calls `shouldBe` []

    it "says of a rerun that the plan has no LocalNet version for why it is not run, and starts no LocalNet for it" $ \dir -> do
      (records, calls) <- session dir [container "-repo-1-test" (answer 101 cargoNeededNode)] [(own "repo-1"){plannedRerun = Just (NoRerun "the bot pins no images and compose tree for LocalNet 0.7.0")}]
      unstarted records `shouldBe` [("repo-1-localnet", "not run: the bot pins no images and compose tree for LocalNet 0.7.0; a rerun of repo-1, whose tests needed a running service")]
      started calls `shouldBe` ["repo-1-fetch", "repo-1-test"]

    it "says of a rerun whose LocalNet did not start why it is not run, and which run it was to rerun" $ \dir -> do
      (records, _) <- session dir [container "-repo-1-test" (answer 101 cargoNeededNode), composeUp (answer 1 "no space left on device")] [own "repo-1"]
      unstarted records `shouldBe` [("repo-1-localnet", "not run: its LocalNet 0.9.3 could not be used: docker compose did not bring it up: no space left on device; a rerun of repo-1, whose tests needed a running service")]

    it "says of a rerun, too, why it is not run when the LocalNet that another run asked for did not start" $ \dir -> do
      let why = "docker compose did not bring it up: no space left on device"
      (records, _) <- session dir [container "-repo-1-test" (answer 101 cargoNeededNode), composeUp (answer 1 "no space left on device")] (own "repo-1" : runs)
      unstarted records `shouldBe` withoutLocalnet why <> [("repo-1-localnet", "not run: its LocalNet 0.9.3 could not be used: " <> why <> "; a rerun of repo-1, whose tests needed a running service")]

    it "tests a workspace again, after the other runs and with or without a LocalNet, without the package that did not build, and once more without a second one while a place is left, but not once a test ran" $ \dir -> do
      let stopping = [container "-repo-1-test" (answer 101 (cargoStopped "acme-cli")), container "-repo-1-rest-test" (answer 101 (cargoStopped "acme-core"))]
          workspace = (planned "repo-1" Nothing){plannedMembers = ["acme-cli", "acme-core", "acme-ledger"]}
          reruns places localnet = do
            (records, _) <- sessionWith (\config -> config{sessionReruns = places}) dir stopping [workspace, planned "a1" localnet]
            pure [(recordId record, snd (T.breakOnEnd "; " (recordDetail record))) | record <- drop 2 records]
          first = ("repo-1-rest", "a rerun of repo-1, whose build stopped at acme-cli")
          second = ("repo-1-rest-rest", "a rerun of repo-1-rest, whose build stopped at acme-core")
      mapM (uncurry reruns) [(2, Nothing), (2, Just "0.9.3"), (1, Nothing)] `shouldReturn` [[first, second], [first, second], [first]]
      (tested, _) <- session dir [container "-repo-1-test" (answer 101 (cargoFailed <> cargoStopped "acme-cli"))] [workspace]
      map recordId tested `shouldBe` ["repo-1"]

    it "runs a workspace once more on it when its tests lacked a node, also those of the rerun without a package that did not build" $ \dir -> do
      let failing suffix printed = container suffix (answer 101 printed)
          ids rules = map recordId . fst <$> session dir rules [(own "repo-1"){plannedMembers = ["acme-cli", "acme-core"]}]
      ids [failing "-repo-1-test" cargoNeededNode] `shouldReturn` ["repo-1", "repo-1-localnet"]
      ids [failing "-repo-1-test" (cargoStopped "acme-cli"), failing "-repo-1-rest-test" cargoNeededNode] `shouldReturn` ["repo-1", "repo-1-rest", "repo-1-rest-localnet"]

    it "starts no LocalNet for a rerun once the session has used up the CPU time of one review, and names the limit" $ \dir -> do
      used <- newIORef 500
      let busy = container "-repo-1-test" (modifyIORef' used (+ 240) >> answer 101 cargoNeededNode)
      (records, calls) <- session dir [cpuUsed (readIORef used), busy] [own "repo-1"]
      unstarted records `shouldBe` [("repo-1-localnet", "not run: the test environment's limit of 240 minutes of CPU time for one review was reached before the run could start; a rerun of repo-1, whose tests needed a running service")]
      filter (["docker", "compose"] `isPrefixOf`) calls `shouldBe` []

    it "leaves a run on it unverified that did not pass when LocalNet was down after it or Docker did not answer, and says so before the run's own reason" $ \dir ->
      forM_
        [ (on ["docker", "inspect", "--format"] (answer 0 (cantonWas "exited false")), "was down after the run: canton exited")
        , (on ["docker", "inspect", "--format"] (answer 0 (cantonWas "running true")), "was down after the run: canton had a process killed at its memory limit")
        , (on ["docker", "ps", "-aq"] (answer 0 ""), "was down after the run: canton is gone, splice is gone, nginx is gone, postgres is gone")
        , (on ["docker", "ps", "-aq"] (answer 1 ""), "could not be read after the run: Docker did not answer")
        , (on ["docker", "inspect", "--format"] (answer 1 ""), "could not be read after the run: Docker did not answer")
        ]
        $ \(rule, said) -> do
          (records, _) <- session dir [container "-test" (answer 101 cargoFailed), rule] runs
          map recordStatus records `shouldBe` [Fail, Unverified]
          map recordDetail (drop 1 records) `shouldBe` ["LocalNet 0.9.3 " <> said <> ", so the run's result does not count: the project's own tests failed: parses_amounts: assertion failed: amount > 0"]

    it "leaves a rerun unverified that failed when LocalNet was down after it, and says both" $ \dir -> do
      (records, _) <- session dir [container "-repo-1-test" (answer 101 cargoNeededNode), container "-repo-1-localnet-test" (answer 101 cargoFailed), on ["docker", "ps", "-aq"] (answer 0 "")] [own "repo-1"]
      map recordStatus records `shouldBe` [Unverified, Unverified]
      map recordDetail (drop 1 records) `shouldSatisfy` all ("LocalNet 0.9.3 was down after the run: canton is gone" `T.isInfixOf`)
      map recordDetail (drop 1 records) `shouldSatisfy` all ("; a rerun of repo-1, whose tests needed a running service" `T.isSuffixOf`)

    it "keeps a run on it that passed, without asking Docker, and one that failed while LocalNet ran" $ \dir -> do
      (passed, calls) <- session dir [on ["docker", "inspect", "--format"] (answer 0 (cantonWas "exited false"))] runs
      map recordStatus passed `shouldBe` [Pass, Pass]
      filter (["docker", "ps", "-aq"] `isPrefixOf`) calls `shouldBe` []
      (failed, _) <- session dir [container "-a2-test" (answer 101 cargoFailed)] runs
      map recordStatus failed `shouldBe` [Pass, Fail]

    it "asks Docker, after a run on it that failed, only for the containers of this session's LocalNet" $ \dir -> do
      (_, calls) <- session dir [container "-a2-test" (answer 101 cargoFailed)] runs
      filter (["docker", "ps", "-aq"] `isPrefixOf`) calls `shouldBe` [["docker", "ps", "-aq", "--filter", "label=com.docker.compose.project=dfr-ln-sd44066b319cb"]]

    it "starts no LocalNet from a compose tree that differs from its pins, and runs the other runs" $ \dir -> do
      TIO.writeFile (treeDir (dir </> "bundle") "0.9.3" </> "compose.yaml") "services: {evil: {}}\n"
      (records, calls) <- session dir [] runs
      unstarted records `shouldBe` withoutLocalnet "the compose tree of LocalNet 0.9.3 on this host is not the pinned one"
      started calls `shouldBe` ["a1-fetch", "a1-test"]
      filter (["docker", "compose"] `isPrefixOf`) calls `shouldBe` []
      leftOver calls `shouldBe` []

    it "runs nothing on a LocalNet whose folders or files cannot be written, says which, takes it down and runs the other runs" $ \dir ->
      forM_
        [ (blockFolder dir "localnet-pg", "its data folder could not be made: File exists")
        , (blockFolder dir "localnet", "the scripts that check it could not be copied: Not a directory")
        , (createDirectoryIfMissing True (sessionDisk dir </> "localnet/run/localnet.env"), "the files that a run on it reads could not be written: Is a directory")
        ]
        $ \(block, why) -> do
          block
          (records, calls) <- session dir [] runs
          map recordStatus records `shouldBe` [Pass, Unverified]
          unstarted records `shouldBe` withoutLocalnet why
          leftOver calls `shouldBe` []

    it "starts no LocalNet and makes no network for it when the session has no time left, and says so for a run that asked for one" $ \dir -> do
      (records, calls) <- sessionWith (lasting 0) dir [] [planned "a2" (Just "0.9.3")]
      unstarted records `shouldBe` withoutLocalnet "the review's run window ended before it could start"
      length (filter (["docker", "network", "create"] `isPrefixOf`) calls) `shouldBe` 1
      filter (["docker", "compose"] `isPrefixOf`) calls `shouldBe` []
      leftOver calls `shouldBe` []

    it "gives compose five minutes to bring LocalNet up and its docker command six, and neither longer than the session has left" $ \dir -> do
      let given minutes = do
            (commands, _) <- standIn healthy
            config <- sessionIn dir
            limitsOfUp <- newIORef []
            let docker cap added args seconds logFile = do
                  modifyIORef' limitsOfUp ([(read wait :: Int, seconds) | ("--wait-timeout", wait) <- zip args (drop 1 args)] <>)
                  commandsDocker commands cap added args seconds logFile
            _ <- runSession commands{commandsDocker = docker} (lasting minutes config) runs
            readIORef limitsOfUp
      given 60 `shouldReturn` [(300, 360)]
      map (\(wait, seconds) -> max wait seconds <= 60) <$> given 1 `shouldReturn` [True]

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

    it "runs nothing on a LocalNet when the host's own address cannot be read for the probe to check, and takes it down" $ \dir -> do
      (records, calls) <- session dir [on ["ip", "-4", "route", "get"] (answer 2 "")] runs
      unstarted records `shouldBe` withoutLocalnet "the host's own address could not be read"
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

    it "runs nothing on a LocalNet whose provisioning made every party but did not end cleanly" $ \dir -> do
      (records, calls) <- session dir [container "-ln-provision" (answer 1 provisioned)] runs
      unstarted records `shouldBe` withoutLocalnet "provisioning did not end cleanly"
      started calls `shouldBe` ["ln-probe", "ln-provision", "a1-fetch", "a1-test"]
      leftOver calls `shouldBe` []

    it "takes LocalNet down before it removes the run network that LocalNet's containers are on" $ \dir -> do
      (_, calls) <- session dir [] runs
      let tag = sessionTag sessionName
          down = ["docker", "compose", "-p", T.unpack (localnetProject tag), "down", "-v"]
          runNetworkGone = ["docker", "network", "rm", "-f", T.unpack (localnetRunNetwork tag)]
      filter (`elem` [down, runNetworkGone]) calls `shouldBe` [down, runNetworkGone]

    it "takes LocalNet down and removes every network when a run on it throws" $ \dir -> do
      (commands, calls) <- standIn (container "-a2-test" (ioError (userError "the host's disk is full")) : healthy)
      config <- sessionIn dir
      runSession commands config runs `shouldThrow` anyIOException
      ran <- calls
      started ran `shouldBe` ["ln-probe", "ln-provision", "a1-fetch", "a1-test", "a2-fetch", "a2-test"]
      leftOver ran `shouldBe` []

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
session = sessionWith id

-- | 'session' with a change to the session's settings.
sessionWith :: (SessionConfig -> SessionConfig) -> FilePath -> [Rule] -> [PlannedRun] -> IO ([RunRecord], [[String]])
sessionWith change dir rules runs = do
  (commands, calls) <- standIn (rules <> healthy)
  config <- sessionIn dir
  records <- runSession commands (change config) runs
  ran <- calls
  pure (records, ran)

-- | The session's settings with this many minutes for the review.
lasting :: Int -> SessionConfig -> SessionConfig
lasting minutes config = config{sessionLimits = limits{testMinutesPerReview = minutes}}

-- | 'session' that has to end three seconds from now, half an hour before
-- the review's deadline. The rules are given its end. No fetch is to end
-- near it: a step gets whole seconds, so on a slow machine its own time
-- limit could end it first.
sessionToDeadline :: FilePath -> (UTCTime -> [Rule]) -> [PlannedRun] -> IO ([RunRecord], [[String]])
sessionToDeadline dir rules runs = do
  end <- addUTCTime 3 <$> getCurrentTime
  sessionWith (\config -> config{sessionDeadline = minutesAfter (testMinutesForVerdicts limits) end}) dir (rules end) runs

-- | Wait until the clock shows this moment.
waitUntil :: UTCTime -> IO ()
waitUntil moment = do
  now <- getCurrentTime
  when (now < moment) (threadDelay 10_000 >> waitUntil moment)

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
      , sessionReruns = 2
      }

-- | The disk of that session, where each run has a folder.
sessionDisk :: FilePath -> FilePath
sessionDisk dir = mountPoint (dir </> "session")

-- | Put a plain file on that disk where the session makes a folder of this
-- name, which then fails.
blockFolder :: FilePath -> FilePath -> IO ()
blockFolder dir folder = do
  createDirectoryIfMissing True (takeDirectory path)
  TIO.writeFile path ""
  where
    path = sessionDisk dir </> folder

-- | The id of a session of review 554. Its subnets are numbered 129, so
-- the Postgres address in the probe's lines is this session's own.
sessionName :: Text
sessionName = "554-1797095913-1"

-- | A run of a Rust repository, on the LocalNet of the given version.
planned :: Text -> Maybe Text -> PlannedRun
planned ident localnet =
  PlannedRun
    { plannedId = ident
    , plannedRepo = "example/repo"
    , plannedSha = "0123456789abcdef0123456789abcdef01234567"
    , plannedCommand = "cargo test"
    , plannedFetch = "cargo fetch"
    , plannedPackages = ""
    , plannedTest = "cargo test --offline --workspace -- --show-output"
    , plannedSources = ["source", "rust"]
    , plannedLocalnet = localnet
    , plannedRerun = Nothing
    , plannedMembers = []
    , plannedSkip = Nothing
    }

-- | The runs that are not run, each with the reason its record gives.
unstarted :: [RunRecord] -> [(Text, Text)]
unstarted records = [(recordId record, recordDetail record) | record <- records, isNothing (recordLog record)]

-- | What a session of three runs does when the fetch of @a2@ reaches this
-- limit: @a1@ keeps its result, nothing starts after that fetch, and @a2@
-- and @a3@ say which limit it was.
stopsInA2 :: FilePath -> [Rule] -> Text -> Expectation
stopsInA2 dir rules limit = do
  (records, calls) <- session dir rules [planned "a1" Nothing, planned "a2" Nothing, planned "a3" Nothing]
  map recordStatus records `shouldBe` [Pass, Unverified, Unverified]
  unstarted records `shouldBe` [("a2", "not run: its dependencies were fetched, but " <> reached <> " before its command could run"), ("a3", "not run: " <> reached <> " before the run could start")]
  started calls `shouldBe` ["a1-fetch", "a1-test", "a2-fetch"]
  leftOver calls `shouldBe` []
  where
    reached = "the test environment's limit of " <> limit <> " for one review was reached"

-- | What a session with a limit of 0 minutes of CPU time does when the
-- reading of the slice's @cpu.stat@ gets the first answer as the session
-- opens and the second before each step: it runs its run, since what the
-- session has used cannot be told.
passesWithReadings :: FilePath -> IO Answer -> IO Answer -> Expectation
passesWithReadings dir opening later = do
  readings <- newIORef (0 :: Int)
  let nothingLeft config = config{sessionLimits = limits{testCpuMinutes = 0}}
      reading = on ["cat"] $ do
        earlier <- atomicModifyIORef' readings (\n -> (n + 1, n))
        if earlier == 0 then opening else later
  (records, _) <- sessionWith nothingLeft dir [reading] [planned "a1" Nothing]
  map recordStatus records `shouldBe` [Pass]

-- | The containers the session ran with @docker run@, in order, by the
-- part of their names after the session's own: @a1-fetch@, @ln-probe@.
started :: [[String]] -> [String]
started calls = [ownPart name | "docker" : "run" : "--name" : name : _ <- calls]

-- | The containers the session killed, in order, named as in 'started'.
killed :: [[String]] -> [String]
killed calls = [ownPart name | ["docker", "kill", name] <- calls]

-- | The part of a container's name after the session's own.
ownPart :: String -> String
ownPart = drop (length (T.unpack (sessionNetwork (sessionTag sessionName)) <> "-"))

-- | The action's result, or a failure when it has not ended within ten
-- seconds: a session that waits for a container nobody kills never ends.
inTime :: IO a -> IO a
inTime action = timeout 10_000_000 action >>= maybe (fail "the session did not end within ten seconds") pure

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
  , answerProxyLogs :: [(FilePath, Text)]
  -- ^ What the proxy wrote to its logs meanwhile, by the log's name.
  }

-- | A command that exited with this code after printing this.
answer :: Int -> Text -> IO Answer
answer code out = pure Answer{answerExit = code, answerOut = out, answerProxyLogs = []}

-- | The answer, while the proxy wrote this text to its log of this name.
proxyWrote :: FilePath -> Text -> IO Answer -> IO Answer
proxyWrote file text reply = (\said -> said{answerProxyLogs = (file, text) : answerProxyLogs said}) <$> reply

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

-- | Answer @cat@ of the slice's @cpu.stat@ as the kernel does once the
-- slice's containers have used this many minutes of CPU time.
cpuUsed :: IO Int -> Rule
cpuUsed used = on ["cat", "/sys/fs/cgroup/dfreview.slice/cpu.stat"] $ do
  minutes <- used
  answer 0 ("usage_usec " <> T.pack (show (minutes * 60_000_000)) <> "\n")

-- | Docker and the host's other commands, played by rules: the first rule
-- that knows a command answers it, and a command that no rule knows exits
-- 0 and prints nothing. What an answer says the proxy wrote goes into the
-- folder that the proxy's container mounts for its logs, when every user
-- may write there, since Squid runs as @nobody@. The second result gives
-- every command so far, oldest first.
standIn :: [Rule] -> IO (Commands, IO [[String]])
standIn rules = do
  calls <- newIORef []
  proxyLogs <- newIORef Nothing
  let reply command = do
        atomicModifyIORef' calls (\done -> (command : done, ()))
        fromMaybe (answer 0 "") (listToMaybe (mapMaybe ($ command) rules))
      docker _ _ args _ logFile = do
        forM_ (squidLogs args) $ \folder -> do
          mode <- fileMode <$> getFileStatus folder
          when (mode `intersectFileModes` otherWriteMode == otherWriteMode) (writeIORef proxyLogs (Just folder))
        said <- reply ("docker" : args)
        logs <- readIORef proxyLogs
        sequence_ [BS.appendFile (folder </> file) (TE.encodeUtf8 text) | Just folder <- [logs], (file, text) <- answerProxyLogs said]
        BS.writeFile logFile (TE.encodeUtf8 (answerOut said))
        -- 124 is what a docker command that its time limit ended gives
        pure (Just (answerExit said), answerExit said == 124)
      printed (Cmd program args) = do
        said <- reply (program : args)
        pure (if answerExit said == 0 then Just (T.strip (answerOut said)) else Nothing)
  pure (Commands{commandsDocker = docker, commandsOutput = printed}, reverse <$> readIORef calls)

-- | The folder that a container's arguments mount where Squid writes its
-- logs.
squidLogs :: [String] -> Maybe FilePath
squidLogs args = listToMaybe [T.unpack folder | arg <- args, Just folder <- [T.stripSuffix ":/var/log/squid" (T.pack arg)]]

-- | A host where everything works: Docker answers in its own form, Squid
-- starts with the check of TLS names and runs on, LocalNet's probe and
-- provisioning print what they print when every step passes, and LocalNet
-- stays up.
healthy :: [Rule]
healthy =
  [ on ["docker", "start"] (proxyWrote "cache.log" squidStarted (answer 0 ""))
  , on ["docker", "wait"] (threadDelay 60_000_000 >> answer 0 "0")
  , on ["docker", "container", "inspect"] (answer 0 "2026-12-12T17:21:40.505771366Z false")
  , on ["docker", "network", "inspect"] (answer 0 "true true")
  , on ["docker", "ps", "-q"] (answer 0 "3f2a1b0c9d8e")
  , on ["docker", "ps", "-aq"] (answer 0 "3f2a1b0c9d8e\n4a3b2c1d0e9f\n5b4c3d2e1f0a\n6c5d4e3f2a1b")
  , on ["docker", "inspect", "--format"] (answer 0 (cantonWas "running false"))
  , on ["docker", "inspect", "-f"] (answer 0 "10.232.129.6")
  , on ["ip", "-4", "route", "get"] (answer 0 "1.1.1.1 via 192.0.2.1 dev eth0 src 192.0.2.10 uid 0\n    cache")
  , cpuUsed (pure 500)
  , container "-ln-probe" (answer 0 probed)
  , container "-ln-provision" (answer 0 provisioned)
  , container "-fetch" (answer 0 "SHA=0123456789abcdef0123456789abcdef01234567\n")
  , container "-test" (answer 0 cargoPassed)
  ]

-- | What @docker inspect@ prints of LocalNet's four services, each with its
-- state and whether a process of it was killed at its memory limit:
-- canton's as given, and the others running.
cantonWas :: Text -> Text
cantonWas state = T.unlines ["canton " <> state, "splice running false", "postgres running false", "nginx running false"]

-- | What Squid writes to its cache log when it starts and checks the TLS
-- names of its tunnels.
squidStarted :: Text
squidStarted =
  T.unlines
    [ "2026/12/22 19:48:08| Accepting SSL bumped HTTP Socket connections at conn3 local=10.231.77.2:3128 remote=[::] FD 13 flags=9"
    , "    listening port: 10.231.77.2:3128"
    ]

-- | What Squid prints when its certificate does not load.
squidStopped :: Text
squidStopped =
  T.unlines
    [ "2026/12/22 19:47:41| FATAL: HTTP_port 10.231.78.2:3128 initialization error"
    , "2026/12/22 19:47:41| Squid Cache (Version 7.6): Terminated abnormally."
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

-- | What phase 2 of a Rust run printed when a node refused the connection
-- of each of its two tests, the first of which does not name the address.
cargoNeededNode :: Text
cargoNeededNode =
  T.unlines
    [ "running 2 tests"
    , "test submits_a_command ... FAILED"
    , "test opens_the_wallet ... FAILED"
    , "failures:"
    , "---- submits_a_command stdout ----"
    , "called `Result::unwrap()` on an `Err` value: Os { code: 111, kind: ConnectionRefused, message: \"Connection refused\" }"
    , "---- opens_the_wallet stdout ----"
    , "the participant at 127.0.0.1:3975 did not answer: Connection refused (os error 111)"
    , "failures:"
    , "test result: FAILED. 0 passed; 2 failed; 0 ignored"
    ]

-- | What phase 2 of a Rust run printed when its test failed an assertion.
cargoFailed :: Text
cargoFailed =
  T.unlines
    [ "running 1 test"
    , "test parses_amounts ... FAILED"
    , "failures:"
    , "---- parses_amounts stdout ----"
    , "assertion failed: amount > 0"
    , "failures:"
    , "test result: FAILED. 0 passed; 1 failed; 0 ignored"
    ]

-- | What phase 2 of a Rust run printed last when this package did not compile.
cargoStopped :: Text -> Text
cargoStopped package = "error: could not compile `" <> package <> "` (lib) due to 1 previous error\n"

-- | What phase 2 of a Rust run printed when its three tests passed.
cargoPassed :: Text
cargoPassed =
  T.unlines
    [ "running 3 tests"
    , "test result: ok. 3 passed; 0 failed; 0 ignored; 0 measured; 0 filtered out; finished in 0.01s"
    , "[dfreview] /tmp has 524288 of 524288 blocks free"
    ]
