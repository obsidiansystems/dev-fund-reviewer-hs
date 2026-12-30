-- | What the output readers make of real-looking logs: the runners'
-- counts, printed skips, and the statuses of a run's two phases.
module Dfreview.Sandbox.OutputSpec (spec) where

import Control.Exception (evaluate)
import Data.Foldable (forM_)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Sandbox.Docker (Phase (..), phaseCommand)
import Dfreview.Sandbox.Output
import Dfreview.Sandbox.Output.Counts (testCounts)
import Dfreview.Sandbox.Plan.DamlPackages (fetchWords, remoteWords)
import Dfreview.Sandbox.Plan.DamlScript (sandboxNotStarted, sandboxStarted)
import Dfreview.Sandbox.Plan.Node (neitherScript)
import Dfreview.Types.Check (Status (..), TestCounts (..))
import Dfreview.Types.Sandbox (Network (..))
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Output" $ do
  it "counts cargo's summary lines" $
    testCounts
      ( T.unlines
          [ "running 3 tests"
          , "test a::it_works ... ok"
          , "test a::skipped_one ... ignored"
          , "test result: ok. 2 passed; 0 failed; 1 ignored; 0 measured; 0 filtered out"
          ]
      )
      `shouldBe` Just TestCounts{testsPassed = 2, testsFailed = 0, testsSkipped = 1, testsPrintedSkip = 0}

  it "counts pytest's framed last line" $
    testCounts "tests/a.py .sF\n============ 1 failed, 10 passed, 1 skipped in 1.20s ============"
      `shouldBe` Just TestCounts{testsPassed = 10, testsFailed = 1, testsSkipped = 1, testsPrintedSkip = 0}

  it "counts go test -v's lines per test" $
    testCounts
      ( T.unlines
          [ "=== RUN TestOne"
          , "--- PASS: TestOne (0.00s)"
          , "=== RUN TestTwo"
          , "--- FAIL: TestTwo (0.00s)"
          ]
      )
      `shouldBe` Just TestCounts{testsPassed = 1, testsFailed = 1, testsSkipped = 0, testsPrintedSkip = 0}

  it "counts a go package that failed with no failed test as one failed test beside those that go test -v lists, and none more for a package whose own test failed" $
    testCounts
      ( T.unlines
          [ "=== RUN   TestOne"
          , "--- PASS: TestOne (0.00s)"
          , "ok  \texample.com/x/codec\t0.012s"
          , "=== RUN   TestTwo"
          , "--- FAIL: TestTwo (0.00s)"
          , "FAIL"
          , "FAIL\texample.com/x/rounds\t0.014s"
          , "panic: open testdata/ledger.json: no such file or directory"
          , "FAIL\texample.com/x/ledger\t0.039s"
          ]
      )
      `shouldBe` Just TestCounts{testsPassed = 1, testsFailed = 2, testsSkipped = 0, testsPrintedSkip = 0}

  it "counts jest's summary" $
    testCounts "Tests: 1 failed, 2 skipped, 5 passed, 8 total"
      `shouldBe` Just TestCounts{testsPassed = 5, testsFailed = 1, testsSkipped = 2, testsPrintedSkip = 0}

  it "counts the scripts that dpm script ran on a ledger, also one with a long error, and no line that only looks like theirs" $
    testCounts
      ( T.unlines
          [ "Acme.Auction.Test.Demos:lotGoesToTheHighestBid SUCCESS"
          , "Acme.Auction.Test.Demos:bidderCan'tBlockTheSale SUCCESS"
          , "Acme.Auction.Test.Demos:whoSeesWhat FAILURE (com.digitalasset.daml.lf.engine.script.Script$FailedCmd: Command submitMustFail failed)"
          , "Acme.Auction.Test.Demos:lotWithoutABid FAILURE (com.digitalasset.daml.lf.engine.script.Script$FailedCmd: Command Submit failed: " <> T.replicate 500 "1" <> ")"
          , "Acme.Auction:total SUCCESS of 3"
          , "Total time SUCCESS"
          ]
      )
      `shouldBe` Just TestCounts{testsPassed = 2, testsFailed = 2, testsSkipped = 0, testsPrintedSkip = 0}

  it "counts the scripts of each Daml package in the summary that SDK 3.7 prints, also in colours, and nothing for a package with none" $ do
    let summed package = T.unlines ["Running tests (" <> package <> ") ...", "Test Summary (" <> package <> "): 2 passed", "daml/Main.daml: 2 tests passed"]
        failing = "\ESC[4;1mTest Summary (escrow-tests)\ESC[m: \ESC[91m3 failed\ESC[m, 11 passed\ndaml/Main.daml: 3 tests \ESC[91mfailed\ESC[m\n"
    testCounts (summed "escrow" <> failing <> summed "auction")
      `shouldBe` Just TestCounts{testsPassed = 15, testsFailed = 3, testsSkipped = 0, testsPrintedSkip = 0}
    testCounts "Running tests (escrow) ...\nTest Summary (escrow): 2 failed, 0 passed" `shouldBe` Just TestCounts{testsPassed = 0, testsFailed = 2, testsSkipped = 0, testsPrintedSkip = 0}
    testCounts "Running tests (escrow) ...\nTest Summary (escrow): No tests found" `shouldBe` Nothing

  it "counts ScalaTest's own totals of each sbt project, a suite that stopped as a failed test" $
    testCounts
      ( T.unlines
          [ "[info] Suites: completed 1, aborted 0"
          , "[info] Tests: succeeded 3, failed 0, canceled 1, ignored 2, pending 4"
          , "[info] All tests passed."
          , "[info] Suites: completed 3, aborted 1"
          , "[info] Tests: succeeded 1, failed 5, canceled 0, ignored 0, pending 0"
          , "[info] *** 1 SUITE ABORTED ***"
          , "[info] *** 5 TESTS FAILED ***"
          ]
      )
      `shouldBe` Just TestCounts{testsPassed = 4, testsFailed = 6, testsSkipped = 7, testsPrintedSkip = 0}

  it "counts sbt's own total in place of ScalaTest's totals of the same project, and beside those of another one" $ do
    let passing = "[info] Suites: completed 1, aborted 0\n[info] Tests: succeeded 3, failed 0, canceled 0, ignored 0, pending 0\n"
        failing = "[info] Suites: completed 3, aborted 1\n[info] Tests: succeeded 1, failed 5, canceled 0, ignored 0, pending 0\n"
        both = "[info] ScalaTest\n" <> failing <> "[error] Error: Total 9, Failed 6, Errors 1, Passed 2\n"
        another = "[info] Passed: Total 5, Failed 0, Errors 0, Passed 5"
        counts passed failed = Just TestCounts{testsPassed = passed, testsFailed = failed, testsSkipped = 0, testsPrintedSkip = 0}
    testCounts both `shouldBe` counts 2 7
    testCounts (passing <> another) `shouldBe` counts 8 0
    testCounts (passing <> "[info] Passed: Total 3, Failed 0, Errors 0, Passed 3") `shouldBe` counts 3 0
    testCounts (both <> passing <> another) `shouldBe` counts 10 7
    testCounts (failing <> "[error] Failed tests:\n[error] \tcom.acme.LedgerSpec\n[error] Error: Total 7, Failed 5, Errors 1, Passed 1") `shouldBe` counts 2 12

  it "counts a passing test that printed it skipped its work" $
    testCounts
      ( T.unlines
          [ "test a::needs_a_node ... ok"
          , "successes:"
          , "---- a::needs_a_node stdout ----"
          , "skipping: no node reachable"
          , "test result: ok. 1 passed; 0 failed; 0 ignored"
          ]
      )
      `shouldBe` Just TestCounts{testsPassed = 1, testsFailed = 0, testsSkipped = 0, testsPrintedSkip = 1}

  it "gives no counts when no runner printed a summary" $
    testCounts "hello world" `shouldBe` Nothing

  it "quotes the last error line of a failed log, not npm's pointer to its own log or a later warning, and a warning when the log has nothing else" $ do
    let warned = "warning: build failed, waiting for other jobs to finish..."
    failLine (T.unlines ["[dfreview] setup done", "npm ERR! Test failed. See above.", "exit 1"])
      `shouldSatisfy` T.isInfixOf "Test failed"
    failLine "npm error code EUSAGE\nnpm error A complete log of this run can be found in: /w/home/.npm/_logs/debug-0.log"
      `shouldBe` "npm error code EUSAGE"
    failLine ("error: failed to run custom build command for `demo v0.1.0`\n" <> warned) `shouldBe` "error: failed to run custom build command for `demo v0.1.0`"
    failLine warned `shouldBe` warned

  it "quotes the last line of a failed log that has no error line, not an earlier one that starts with Missing" $
    failLine "Missing optional dependency 'tables'.\nTraceback (most recent call last):\n  File \"pay.py\", line 3, in <module>\nKeyError: 'amount'"
      `shouldBe` "KeyError: 'amount'"

  it "quotes the words of Cabal's error, not the heading with its number" $
    failLine "Error: [Cabal-7107]\nCould not resolve dependencies:\n[__0] next goal: ledger (user goal)\nAfter searching the rest of the dependency tree exhaustively, these were the goals I've had most trouble fulfilling: ledger"
      `shouldBe` "After searching the rest of the dependency tree exhaustively, these were the goals I've had most trouble fulfilling: ledger"

  it "quotes the words of a Haskell program's error, not the call stack below them" $ do
    failLine "damlc: Failed to parse daml.yaml at /w/src/v1a\nNo TARGET_ROOT\nCallStack (from HasCallStack):\n  error, called at compiler/Damlc.hs:1641:14 in damlc:Damlc\n"
      `shouldBe` "damlc: Failed to parse daml.yaml at /w/src/v1a"
    failLine "loader: no such party\n\nHasCallStack backtrace:\n  error, called at app/Main.hs:7:3 in main:Main\n" `shouldBe` "loader: no such party"

  it "quotes the last error of a failed Maven log, not the lines after it that say where to read more or how to resume" $ do
    let quotes failure pointers = failLine (T.unlines (failure : pointers)) `shouldBe` failure
        surefire version = "[ERROR] Failed to execute goal org.apache.maven.plugins:maven-surefire-plugin:" <> version <> ":test (default-test) on project b: There are test failures."
        readMore =
          [ "[ERROR] "
          , "[ERROR] To see the full stack trace of the errors, re-run Maven with the -e switch."
          , "[ERROR] Re-run Maven using the -X switch to enable full debug logging."
          , "[ERROR] "
          , "[ERROR] For more information about the errors and possible solutions, please read the following articles:"
          , "[ERROR] [Help 1] http://cwiki.apache.org/confluence/display/MAVEN/MojoFailureException"
          ]
    quotes (checkstyleViolation <> " -> [Help 1]") readMore
    quotes (surefire "3.5.2") (["[ERROR] ", "[ERROR] See /w/repo/b/target/surefire-reports for the individual test results.", "[ERROR] -> [Help 1]"] <> readMore)
    quotes (surefire "2.22.2") $
      ["[ERROR] ", "[ERROR] Please refer to /w/repo/b/target/surefire-reports for the individual test results.", "[ERROR] -> [Help 1]"]
        <> readMore
        <> ["[ERROR] ", "[ERROR] After correcting the problems, you can resume the build with the command", "[ERROR]   mvn <args> -rf :b"]

  it "does not blame the delivery for a fetch the proxy refused, and names the hosts it refused" $ do
    let refused = (phase 1 ""){phaseRefused = ["registry.example.com"]}
    classify Offline refused Nothing
      `shouldBe` ( Unverified
                 , "the fetch needed registry.example.com, which is not an approved package source"
                 )

  it "names a refused host after the error that the log of a failed fetch shows, and as the cause when the log has only warnings" $ do
    let refused logText = classify Offline (phase 101 logText){phaseRefused = ["telemetry.example.com"]} Nothing
        warned = "warning: spurious network error (3 tries remaining): [35] SSL connect error (TLS connect error)"
        failure = "error: failed to get `serde` as a dependency of package `widget v0.1.0 (/w/src)`"
    refused (warned <> "\n" <> failure)
      `shouldBe` (Unverified, fetchUnclean <> failure <> "; the proxy refused telemetry.example.com")
    refused warned `shouldBe` (Unverified, "the fetch needed telemetry.example.com, which is not an approved package source")

  it "quotes the error of a failed sbt, Gradle or Yarn fetch, not the total that the tool prints after it"
    $ forM_
      [ ("[error] (update) sbt.librarymanagement.ResolveException: Error downloading com.acme:b_2.13:1.0", "[error] Total time: 3 s, completed Nov 17, 2026, 10:00:00 AM")
      , ("> Could not GET 'https://repo.example.com/b-1.0.pom'. Received status code 403 from server: Forbidden", "BUILD FAILED in 1s")
      , ("➤ YN0035: │ left-pad@npm:1.3.0: The remote server failed to provide the requested resource", "➤ YN0000: └ Completed in 2s 34ms\n➤ YN0000: · Failed with errors in 2s 51ms")
      ]
    $ \(failure, total) ->
      classify Offline (phase 1 (failure <> "\n" <> total)){phaseRefused = ["repo.example.com"]} Nothing
        `shouldBe` (Unverified, "the dependencies could not be downloaded: " <> failure <> "; the proxy refused repo.example.com")

  it "says that the dependencies could not be downloaded when the log of a failed fetch shows a download that failed"
    $ forM_
      [ "go: example.com/x@v1.0.0: Get \"https://proxy.golang.org/example.com/x/@v/v1.0.0.mod\": Forbidden"
      , "fatal: unable to access 'https://github.com/acme/ledger.git/': The requested URL returned error: 503"
      , "error: failed to download from `https://index.crates.io/config.json`"
      , "error: failed to fetch into: /w/home/.cargo/git/db/ledger-4b98"
      , "failed to clone into: /w/home/.cargo/git/db/ledger-4b98"
      , "fatal: could not read Username for 'https://github.com': terminal prompts disabled"
      , "> Could not HEAD 'https://repo.example.com/b-1.0.pom'. Received status code 403 from server: Forbidden"
      , "npm error network request to https://registry.npmjs.org/left-pad failed, reason: connect ETIMEDOUT 192.0.2.7:443"
      , "[ERROR] Could not transfer artifact com.acme:b:pom:1.0 from/to central: status code: 503, reason phrase: Service Unavailable"
      , "error: failed to resolve address for github.com: Temporary failure in name resolution; class=Net (12)"
      ]
    $ \failure -> classify Offline (phase 1 failure) Nothing `shouldBe` (Unverified, "the dependencies could not be downloaded: " <> failure)

  it "says of a fetch that shows no failed download that its step did not end cleanly, and quotes the last cause of Java, cargo or Gradle, else the last error"
    $ forM_
      [ ("Caused by: java.lang.ExceptionInInitializerError\nCaused by: java.util.NoSuchElementException: key not found: ACME_COMPILER\n\t... 97 more\n[error] java.lang.ExceptionInInitializerError", "java.util.NoSuchElementException: key not found: ACME_COMPILER")
      , ("[error] Caused by: java.util.NoSuchElementException: key not found: ACME_COMPILER\n[error] (acmeInstall) failed", "java.util.NoSuchElementException: key not found: ACME_COMPILER")
      , ("error: failed to get `rounds` as a dependency of package `widget v0.1.0 (/w/src)`\n\nCaused by:\n  failed to read `/w/rounds/Cargo.toml`\n\nCaused by:\n  No such file or directory (os error 2)", "No such file or directory (os error 2)")
      , ("\nFAILURE: Build failed with an exception.\n\n* What went wrong:\nExecution failed for task ':compileJava'.\n> Could not resolve all files for configuration ':compileClasspath'.\n   > Could not find com.acme:b:1.0.\n     Required by:\n         root project :\n\n* Try:\n> Run with --info or --debug option to get more log output.\n\nBUILD FAILED in 4s", "Could not find com.acme:b:1.0.")
      , ("[warn] Caused by: java.io.IOException: no statistics\n[error] (acmeInstall) Cannot run program \"acme\"", "[error] (acmeInstall) Cannot run program \"acme\"")
      , ("Caused by: " <> T.replicate 201 "x", T.replicate 199 "x" <> "…")
      , ("[error] /w/src/build.sbt:3: error: ';' expected but string constant found.\n[error] Use 'last' for the full log.\nProject loading failed: (r)etry, (q)uit, (l)ast, or (i)gnore?", "[error] /w/src/build.sbt:3: error: ';' expected but string constant found.")
      ]
    $ \(logText, line) -> classify Offline (phase 1 logText) Nothing `shouldBe` (Unverified, fetchUnclean <> line)

  it "says that a tool ran out of memory during the fetch, and names the host that the proxy refused after that" $ do
    let compiling = "[warn] In the last 10 seconds, 9.73 (99.1%) were spent in GC. [Heap: 0.00GB free of 2.00GB, max 2.00GB]\nAborting due to java.lang.OutOfMemoryError: Java heap space\n#\n# A fatal error has been detected by the Java Runtime Environment:"
    classify Offline (phase 134 compiling){phaseRefused = ["http://metadata.example.com"]} Nothing
      `shouldBe` (Unverified, "a tool ran out of memory during the fetch: Aborting due to java.lang.OutOfMemoryError: Java heap space; the proxy refused http://metadata.example.com")

  it "fails when the delivered code does not compile while a JVM build fetches, and names the hosts the proxy refused" $ do
    let compiled = phase 1 "[INFO] --- compiler:3.13.0:compile (default-compile) @ app ---\n[ERROR] /w/src/src/main/java/App.java:[12,5] cannot find symbol\n[INFO] BUILD FAILURE"
    classify Offline compiled Nothing
      `shouldBe` (Fail, "the delivered code did not compile: [ERROR] /w/src/src/main/java/App.java:[12,5] cannot find symbol")
    classify Offline compiled{phaseRefused = ["telemetry.example.com", "stats.example.com"]} Nothing
      `shouldBe` (Fail, "the delivered code did not compile: [ERROR] /w/src/src/main/java/App.java:[12,5] cannot find symbol; the proxy refused telemetry.example.com, stats.example.com")
    forM_ ["e: file:///w/src/src/main/kotlin/App.kt:12:5 Unresolved reference 'ledger'.", "[error] /w/src/src/main/scala/App.scala:3:8: not found: object ledger"] $ \line ->
      classify Offline compiled{phaseLog = line} Nothing `shouldBe` (Fail, "the delivered code did not compile: " <> line)

  it "does not blame the delivery for a toolchain the image lacks while a JVM build fetches" $ do
    let tooOld = phase 1 "[error] Unsupported class file major version 69\n[error] /w/src/src/main/scala/App.scala:3:8: not found: object ledger"
        (status, why) = classify Offline tooOld Nothing
    status `shouldBe` Unverified
    why `shouldSatisfy` T.isInfixOf "newer toolchain"
    classify Offline tooOld{phaseRefused = ["repo.example.com"]} Nothing
      `shouldBe` (Unverified, "the project needs a newer toolchain than the test environment has: [error] Unsupported class file major version 69; the proxy refused repo.example.com")
    classify Offline tooOld{phaseLog = "[error] Unsupported class file major version 69", phaseRefused = ["repo.example.com"]} Nothing
      `shouldBe` (Unverified, "the project needs a newer toolchain than the test environment has: [error] Unsupported class file major version 69; the proxy refused repo.example.com")
    classify Offline tooOld{phaseLog = "[ERROR] /w/src/src/main/java/App.java:[3,16] cannot access com.acme.Ledger\n  bad class file: /w/home/.m2/repository/com/acme/ledger/1.0/ledger-1.0.jar(com/acme/Ledger.class)\n    class file has wrong version 65.0, should be 61.0"} Nothing
      `shouldBe` (Unverified, "the project needs a newer toolchain than the test environment has: class file has wrong version 65.0, should be 61.0")

  it "says that a Java project needs a newer toolchain where Maven's enforcer or Gradle does, without the path of the JDK that the enforcer refused" $ do
    let needsNewer logText line =
          classify Offline (phase 1 logText) Nothing
            `shouldBe` (Unverified, "the project needs a newer toolchain than the test environment has: " <> line)
        newerMaven = "[ERROR] Detected Maven Version: 3.9.12 is not in the allowed range [3.9.16,)."
        quotedWhole =
          [ "[ERROR] Detected JDK Version: 17.0.20 is not in the allowed range (30,)."
          , "[ERROR] Detected Maven Version: 3.9.12 is not in the allowed range (3.9.12,)."
          , "> No matching toolchains found for requested specification: {languageVersion=26, vendor=any, implementation=vendor-specific} for LINUX on x86_64."
          ]
    needsNewer (refusedJdk "[21,22),[25,26),[26,27)" <> "\n" <> newerMaven) newerMaven
    needsNewer (refusedJdk "[26,27)") "[ERROR] Detected JDK is version 17.0.20-1 which is not in the allowed range [26,27)."
    forM_ quotedWhole $ \line -> needsNewer line line

  it "does not say so when the image has the Java asked for, when its Maven is too new, or when Maven's enforcer only warned" $ do
    let fetchFailed logText line =
          classify Offline (phase 1 logText) Nothing
            `shouldBe` (Unverified, fetchUnclean <> line)
        quotedWhole =
          [ "[ERROR] Detected JDK Version: 17.0.20 is not in the allowed range [25,)."
          , "[ERROR] Detected Maven Version: 3.9.12 is not in the allowed range [3.6.0,3.9.0)."
          , "Detected JDK Version: 17.0.20 is not in the allowed range [26,)."
          , "Detected Maven Version: 3.9.12 is not in the allowed range [3.9.16,)."
          , "> No matching toolchains found for requested specification: {languageVersion=25, vendor=any, implementation=vendor-specific} for LINUX on x86_64."
          ]
    fetchFailed (refusedJdk "[21,22)") "[ERROR] Detected JDK is version 17.0.20-1 which is not in the allowed range [21,22)."
    forM_ quotedWhole $ \line -> fetchFailed line line

  it "says that a Haskell project needs another compiler or a C library than the test environment has, also when only the build finds that out" $ do
    let otherGhc = "the project needs another version of the Haskell compiler than the test environment has: "
        cLibrary = "the project needs a C library that the test environment does not have: "
        missing = "* Missing (or bad) C libraries: sodium, secp256k1"
    forM_
      [ (otherGhc, "[__1] rejecting: base-4.20.2.0/installed-4b98 (conflict: ledger => base<4.19)")
      , (otherGhc, "[__2] rejecting: codec-1.2.0 (conflict: base==4.20.2.0/installed-4b98, codec => base<4.19)")
      , (otherGhc, "Cannot find the program 'ghc'. User-specified path 'ghc-9.6.7' does not refer to an executable and the program is not on the system path.")
      , (cLibrary, "[__0] rejecting: ledger-0.1.0.0 (conflict: pkg-config package libsodium-any, not found in the pkg-config database)")
      ]
      $ \(why, line) ->
        classify Offline (phase 1 ("Resolving dependencies...\nError: [Cabal-7107]\n" <> line)) Nothing `shouldBe` (Unverified, why <> line)
    classify Offline (phase 0 "ok") (Just (phase 0 ("Error: [Cabal-4345]\nMissing dependencies on foreign libraries:\n" <> missing <> "\n[dfreview] build exited 1\nNo tests to run for all the packages in the project")))
      `shouldBe` (Unverified, cLibrary <> missing)
    classify Offline (phase 0 "ok") (Just (phase 1 "src/Lib.hs:1:14: error: [GHC-46537]\n    Unsupported extension: MultilineStrings"))
      `shouldBe` (Unverified, otherGhc <> "Unsupported extension: MultilineStrings")

  it "does not blame the delivery for a fetch that reached its time limit, lacked a tool or was killed for its memory, though a compiler rejected the code before that" $ do
    let compiled = (phase 1 "[ERROR] /w/src/src/main/java/App.java:[12,5] cannot find symbol"){phaseRefused = ["telemetry.example.com"]}
    classify Offline compiled{phaseExit = Nothing, phaseTimedOut = True} Nothing
      `shouldBe` (Unverified, "the fetch reached its time limit before it ended; the proxy refused telemetry.example.com")
    classify Offline compiled{phaseExit = Just 127} Nothing
      `shouldBe` (Unverified, "the test environment's image does not have a tool the fetch needs; the proxy refused telemetry.example.com")
    classify Offline compiled{phaseExit = Just 137, phaseOomKilled = True} Nothing
      `shouldBe` (Unverified, "the fetch was stopped when it used all the memory one container has; the proxy refused telemetry.example.com")

  it "cannot verify a fetch that filled the disk, whatever its log and docker say, names the hosts the proxy refused, and names a time limit or a missing tool before the disk" $ do
    let rejected = "[error] /w/src/src/main/scala/App.scala:3:8: not found: object ledger"
        fetched = (phase 1 rejected){phaseDiskUsed = Just 100}
        said outcome = snd (classify Offline outcome Nothing)
        diskFull = "the fetch used all the disk space the test environment gives one review"
    classify Offline fetched Nothing `shouldBe` (Unverified, diskFull)
    said fetched{phaseOomKilled = True, phaseRefused = ["telemetry.example.com"]} `shouldBe` diskFull <> "; the proxy refused telemetry.example.com"
    said fetched{phaseTimedOut = True} `shouldBe` "the fetch reached its time limit before it ended"
    said fetched{phaseExit = Just 127} `shouldBe` "the test environment's image does not have a tool the fetch needs"
    classify Offline fetched{phaseDiskUsed = Just 94} Nothing `shouldBe` (Fail, "the delivered code did not compile: " <> rejected)

  it "does not take a build tool's warning or a finding of Maven's checkstyle plugin for why a fetch failed" $ do
    let fetched logText = classify Offline (phase 1 logText) Nothing
        afterWarning warned failure = fetched (warned <> "\n" <> failure) `shouldBe` (Unverified, "the dependencies could not be downloaded: " <> T.strip failure)
    afterWarning "w: file:///w/src/src/main/kotlin/App.kt:12:5 Variable 'x' is never used" "> Could not GET 'https://repo.maven.apache.org/maven2/a/b/1.0/b-1.0.pom'. Received status code 502 from server: Bad Gateway"
    afterWarning "[WARNING] /w/src/a/src/main/java/App.java:[12,5] unchecked cast" "[ERROR] Failed to execute goal on project b: Could not resolve dependencies for project com.acme:b:jar:1.0"
    afterWarning "[warn] /w/src/src/main/scala/App.scala:3:8: Unused import" "[error] (update) sbt.librarymanagement.ResolveException: Error downloading com.acme:b_2.13:1.0"
    afterWarning "npm warn EBADENGINE Unsupported engine {" "npm error 502 Bad Gateway - GET https://registry.npmjs.org/left-pad"
    afterWarning " WARN  Unsupported engine: wanted: {\"node\":\">=22\"} (current: {\"node\":\"v20.18.1\",\"pnpm\":\"9.15.0\"})" " ERR_PNPM_FETCH_502  GET https://registry.npmjs.org/left-pad: Bad Gateway - 502"
    forM_ checkstyleFindings $ \finding -> fetched (finding <> "\n" <> checkstyleViolation) `shouldBe` (Unverified, fetchUnclean <> checkstyleViolation)
    fetched "warnings/App.java:3: error: cannot find symbol"
      `shouldBe` (Fail, "the delivered code did not compile: warnings/App.java:3: error: cannot find symbol")

  it "does not take an error of npm's own work for the delivered code's while it fetches, such as a dependency from git that does not compile" $ do
    let fetched logText = fst (classify Offline (phase 1 logText) Nothing)
    fetched "npm error code 2\nnpm error path /w/home/.npm/_cacache/tmp/git-cloneAbCdEf\nnpm error command failed\nnpm error command sh -c tsc\nnpm error src/index.ts(3,7): error TS2322: Type 'string' is not assignable to type 'number'." `shouldBe` Unverified
    fetched "SyntaxError: Unexpected token '<', \"<!DOCTYPE \"... is not valid JSON\n    at JSON.parse (<anonymous>)" `shouldBe` Unverified

  it "passes a fetch that ended well although a host was refused on the way, and says why nothing ran after it" $ do
    let fetched = (phase 0 ""){phaseRefused = ["telemetry.example.com"]}
    classify Offline fetched Nothing `shouldBe` (Pass, "the project has no build or test command that the review runs")
    classify Offline fetched{phaseLog = "[dfreview] " <> neitherScript <> "\nadded 3 packages in 2s"} Nothing
      `shouldBe` (Pass, "the project's package.json has no script named build or test that the review runs, so only its dependencies were installed")

  it "passes a run whose tests passed" $ do
    let fetch = phase 0 "ok"
        test = phase 0 "test result: ok. 3 passed; 0 failed; 0 ignored"
    classify Offline fetch (Just test)
      `shouldBe` ( Pass
                 , "the project's own tests passed: 3 passed, 0 of them printed that they skipped their work"
                 )

  it "fails a run whose tests failed, quoting the failure" $ do
    let fetch = phase 0 "ok"
        test = phase 1 "test result: FAILED. 2 passed; 1 failed; 0 ignored\nerrors: the delivery is wrong"
    classify Offline fetch (Just test)
      `shouldBe` (Fail, "the project's own tests failed: errors: the delivery is wrong")

  it "cannot verify a run that reached its time limit" $ do
    let fetch = phase 0 "ok"
        test = (phase 0 "still running"){phaseExit = Nothing, phaseTimedOut = True}
    classify Offline fetch (Just test) `shouldBe` (Unverified, "the run reached its time limit before it ended")

  describe "a run that did not end cleanly" $ do
    let fetched = phase 0 "ok"
        endedOn network code logText = classify network fetched (Just (phase code logText))
        ended = endedOn Offline
        onDisk used code logText = classify Offline fetched (Just (phase code logText){phaseDiskUsed = Just used})
        diskFull = (Unverified, "the run used all the disk space the test environment gives one review")
        twoFailed = "assertion failed: tries == 2\ntest result: FAILED. 4 passed; 2 failed; 0 ignored"
        -- a log and the line that phase 2 prints last
        lastly free logText = logText <> "\n[dfreview] /tmp has " <> free <> " free\n"
        emptied = lastly "524288 of 524288 blocks"
        tmpFull = (Unverified, "the run used all the space of its /tmp")
        killed code logText = classify Offline fetched (Just (phase code logText){phaseOomKilled = True})

    it "fails when the delivered code does not compile" $ do
      ended 101 "   Compiling demo v0.1.0\nerror[E0425]: cannot find value `x` in this scope\nerror: could not compile `demo` (lib) due to 1 previous error"
        `shouldBe` (Fail, "the delivered code did not compile: in demo, error[E0425]: cannot find value `x` in this scope")
      -- an error without a code is told by cargo's own line, which names its crate
      ended 101 "error: expected expression, found `}`\nerror: could not compile `demo` (lib) due to 1 previous error\nwarning: build failed, waiting for other jobs to finish...\nerror: could not compile `demo-cli` (bin \"demo\") due to 1 previous error"
        `shouldBe` (Fail, "the delivered code did not compile: error: could not compile `demo` (lib) due to 1 previous error")
      -- of a crate whose library compiles, cargo names the target that does not
      ended 101 "error[E0599]: no method named `recover` found\nerror: could not compile `demo` (test \"recovery\") due to 1 previous error"
        `shouldBe` (Fail, "the delivered code did not compile: in demo (test \"recovery\"), error[E0599]: no method named `recover` found")
      ended 101 "error[E0308]: mismatched types\nerror: could not compile `demo` (lib test) due to 1 previous error"
        `shouldBe` (Fail, "the delivered code did not compile: in demo (lib test), error[E0308]: mismatched types")
      fst (ended 2 "src/index.ts(3,7): error TS2322: Type 'string' is not assignable to type 'number'.") `shouldBe` Fail
      fst (ended 1 "./main.go:5:2: undefined: missing") `shouldBe` Fail
      fst (ended 1 "File:     daml/Main.daml\nRange:    10:5-10:8\nSource:   typecheck\nSeverity: DsError\nMessage: Variable not in scope") `shouldBe` Fail
      fst (ended 1 "[ERROR] /w/src/App.java:[12,5] cannot find symbol") `shouldBe` Fail

    it "names the published crates that Cargo left out of a build, which then does not pass, and none that a project's own build leaves out" $ do
      let leftOut project crate = "warning: " <> project <> " v0.1.0 (/w/src) ignoring invalid dependency `" <> crate <> "` which is missing a lib target\n"
          both = leftOut "dfreview-probe" "demo-cli" <> leftOut "dfreview-probe" "demo-gen"
          notBuilt = "the review did not build demo-cli and demo-gen, since Cargo builds a dependency only when it has a library"
      ended 0 (both <> "   Compiling demo v0.1.0") `shouldBe` (Unverified, notBuilt)
      ended 101 (both <> "error[E0425]: cannot find value `x`\nerror: could not compile `demo` (lib) due to 1 previous error")
        `shouldBe` (Fail, "the delivered code did not compile: in demo, error[E0425]: cannot find value `x`; " <> notBuilt)
      ended 101 (both <> "error: failed to run custom build command for `demo v0.1.0`")
        `shouldBe` (Unverified, "the run's command did not end cleanly: error: failed to run custom build command for `demo v0.1.0`; " <> notBuilt)
      ended 101 (both <> "curl: (6) Could not resolve host: github.com")
        `shouldBe` (Unverified, "the run's command needs the network, which the test environment does not provide: curl: (6) Could not resolve host: github.com; " <> notBuilt)
      ended 0 (leftOut "demo" "demo-cli") `shouldBe` (Pass, "the project's own command exited 0")

    it "takes Rust's NotPresent for a missing credential where an error ends in it, not where a build script printed it before its download failed" $ do
      let needing what line = (Unverified, "the run's command needs " <> what <> ", which the test environment does not provide: " <> line)
          unset = "called `Result::unwrap()` on an `Err` value: NotPresent"
          wrapped = "Error: Env(NotPresent)"
          offline = "curl: (6) Could not resolve host: github.com"
      ended 101 unset `shouldBe` needing "credentials" unset
      ended 1 wrapped `shouldBe` needing "credentials" wrapped
      ended 101 ("reqwest feature: Err(NotPresent)\n" <> offline) `shouldBe` needing "the network" offline

    it "cannot verify a run of a Daml package's scripts whose sandbox did not start or stopped answering, whose log shows no script, or where another script had made the party, and judges any other by its scripts" $ do
      let failing = "Main:pays FAILURE (com.digitalasset.daml.lf.engine.script.Script$FailedCmd: Command Submit failed)"
          taken = "Main:swaps FAILURE (com.digitalasset.daml.lf.engine.script.Script$FailedCmd: Party already exists: party Alice::1220d42e4dc9... is already allocated"
          -- a container with no network makes Java print the second line
          onSandbox code said scripts = ended code (T.unlines ([said, "Failed to find a usable hardware address from the network interfaces"] <> scripts))
      -- the sandbox's own log, which the run then prints, says nothing of what the scripts needed
      onSandbox 1 sandboxNotStarted ["java.net.ConnectException: Connection refused"]
        `shouldBe` (Unverified, "the Canton sandbox that the review starts for the scripts did not start in time, so none of them ran")
      onSandbox 0 sandboxStarted [] `shouldBe` (Unverified, "the log shows no script that ran on the Canton sandbox")
      fst (onSandbox 0 sandboxStarted ["Main:swaps SUCCESS"]) `shouldBe` Pass
      onSandbox 1 sandboxStarted [failing, "Main:swaps SUCCESS"] `shouldBe` (Fail, "the project's own tests failed: Main:pays: Command Submit failed")
      onSandbox 1 sandboxStarted [taken, "Main:pays SUCCESS"]
        `shouldBe` (Unverified, "the project's own tests need a fresh ledger, which the test environment does not provide: Party already exists: party Alice::1220d42e4dc9... is already allocated")
      onSandbox 1 sandboxStarted [taken, failing] `shouldBe` (Fail, "the project's own tests failed: Main:pays: Command Submit failed; and 1 more")
      onSandbox 1 sandboxStarted ["Main:slow FAILURE (com.digitalasset.daml.lf.engine.script.Script$FailedCmd: Command Submit failed: UNAVAILABLE: io exception"]
        `shouldBe` (Unverified, "the project's own tests need a running Canton node, and the sandbox that the review started for the scripts stopped answering: Command Submit failed: UNAVAILABLE: io exception")
      onSandbox 1 sandboxStarted ["Connection refused: localhost/127.0.0.1:6865"]
        `shouldBe` (Unverified, "the run's command needs a running Canton node, and the sandbox that the review started for the scripts stopped answering: Connection refused: localhost/127.0.0.1:6865")

    it "fails when a Node build fails, even though the tests then ran and passed" $
      ended 0 "src/a.ts(1,1): error TS1005: ';' expected.\n[dfreview] build exited 2\n# pass 3\n# fail 0"
        `shouldBe` (Fail, "the delivered code did not compile: src/a.ts(1,1): error TS1005: ';' expected.")

    it "fails when a Node build fails, also when its last line has no line end" $
      fst (ended 0 "src/a.ts(1,1): error TS1005: ';' expected.[dfreview] build exited 2\n# pass 3\n# fail 0") `shouldBe` Fail

    it "passes a run whose log has a digit outside ASCII after build exited" $
      fst (ended 0 "[dfreview] build exited \1634\ntest result: ok. 2 passed; 0 failed; 0 ignored") `shouldBe` Pass

    it "fails when a Node build fails, though a line after it says that a build ended with 0" $
      fst (ended 0 "src/a.ts(1,1): error TS1005: ';' expected.\n[dfreview] build exited 2\n[dfreview] build exited 0\n# pass 3\n# fail 0") `shouldBe` Fail

    it "quotes the words of a Daml error, up to the next error or to damlc's own line" $
      forM_ ["File:     daml/Other.daml", "damlc: Error when running Shake build system:"] $ \next ->
        ended 1 ("File:     daml/Main.daml\nSeverity: DsError\nMessage: \n  daml/Main.daml:10:5: error:\n    Variable not in scope: total\n" <> next)
          `shouldBe` (Fail, "the delivered code did not compile: daml/Main.daml:10:5: error: Variable not in scope: total")

    it "fails a Daml package for the scripts that failed, and not as code that does not compile, and quotes the lines that name them, also when another package was tested after it" $ do
      let scriptError = "Source:   Script: pays\nSeverity: DsError\nMessage: \nScript execution failed:\n  Failed with status: UNHANDLED_EXCEPTION/DA.Exception.AssertionFailed:AssertionFailed: the sum is wrong\n"
          olderSummary = "Test Summary\n\ndaml/Main.daml:pays: failed\ndaml/Main.daml:refunds: ok, 1 active contracts, 1 transactions.\n"
          summary = "Test Summary (escrow): 1 failed, 1 passed\nFailed tests (passing tests omitted):\ndaml/Main.daml: 1 test failed: pays\n"
          next = "\n2026-12-29 22:05:06.08 [ERROR]  [test ScriptService] \nSCRIPT SERVICE STDERR: Failed to find a usable hardware address from the network interfaces; using random bytes: 58:c1:4a\nTest Summary (auction): 2 passed\ndaml/Main.daml: 2 tests passed\n"
      ended 1 (scriptError <> olderSummary) `shouldBe` (Fail, "the project's own tests failed: daml/Main.daml:pays: failed")
      ended 1 (scriptError <> olderSummary <> "daml/Main.daml:swaps: failed\n") `shouldBe` (Fail, "the project's own tests failed: daml/Main.daml:pays: failed; daml/Main.daml:swaps: failed")
      ended 1 (scriptError <> summary <> next) `shouldBe` (Fail, "the project's own tests failed: daml/Main.daml: 1 test failed: pays")

    it "names the package of a pnpm or npm workspace whose build fails, unless the compiler's line names it" $ do
      ended 0 "src/a.test.ts(34,7): error TS2722: Cannot invoke an object which is possibly 'undefined'.\n ERR_PNPM_RECURSIVE_RUN_FIRST_FAIL  acme-examples@1.0.3 build: `tsc`\n[dfreview] build exited 2\n# pass 3\n# fail 0"
        `shouldBe` (Fail, "the delivered code did not compile: in acme-examples@1.0.3, src/a.test.ts(34,7): error TS2722: Cannot invoke an object which is possibly 'undefined'.")
      ended 1 "packages/sdk build: src/index.ts(3,7): error TS2322: Type 'string' is not assignable to type 'number'.\n ERR_PNPM_RECURSIVE_RUN_FIRST_FAIL  acme-sdk@1.0.3 build: `tsc`"
        `shouldBe` (Fail, "the delivered code did not compile: packages/sdk build: src/index.ts(3,7): error TS2322: Type 'string' is not assignable to type 'number'.")
      -- npm goes on with the other packages after one that failed
      ended 1 "npm error workspace acme-docs@1.0.3\nsrc/index.ts(3,7): error TS2322: Type 'string' is not assignable to type 'number'.\nnpm error workspace acme-sdk@1.0.3"
        `shouldBe` (Fail, "the delivered code did not compile: in acme-sdk@1.0.3, src/index.ts(3,7): error TS2322: Type 'string' is not assignable to type 'number'.")

    it "quotes GHC's error with the words below its line, if they stand there, and names the package when it is the only one that Cabal did not build" $ do
      let place = "src/Lib.hs:4:12: error: [GHC-83865]"
          mismatch = "• Couldn't match expected type ‘Int’ with actual type ‘[Char]’"
          rejected notBuilt = ended 1 (T.unlines ([place, "    " <> mismatch, "    • In the expression: \"two\" ++ x", "", "Error: [Cabal-7125]"] <> notBuilt))
          failing package = (Fail, "the delivered code did not compile: " <> package <> place <> " " <> mismatch)
      rejected ["Failed to build ledger-0.1.0.0 (which is required by test:spec from ledger-0.1.0.0)."] `shouldBe` failing "in ledger-0.1.0.0, "
      rejected ["Failed to build test:spec from ledger-0.1.0.0.", "Failed to build exe:node from ledger-0.1.0.0."] `shouldBe` failing "in ledger-0.1.0.0, "
      rejected ["Failed to build ledger-0.1.0.0.", "Failed to build codec-0.1.0.0."] `shouldBe` failing ""
      -- a dependency did not build either, and Cabal prints its log before it names the package of the error
      ended 1 (T.unlines [place, "    " <> mismatch, "", "Failed to build codec-1.2.0.", "Build log (", "/w/home/.cabal/logs/ghc-9.10.3/codec-1.2.0-4b98.log", "):", "src/Codec.hs:9:1: error: [GHC-88464] Variable not in scope: tripel", "Error: [Cabal-7125]", "Failed to build codec-1.2.0 (which is required by api-0.1.0.0). See the build log above for details.", "Failed to build ledger-0.1.0.0."])
        `shouldBe` failing ""
      ended 1 "app/Main.hs:3:8: error: [GHC-88464] Variable not in scope: tripel\n  |\n3 | main = tripel"
        `shouldBe` (Fail, "the delivered code did not compile: app/Main.hs:3:8: error: [GHC-88464] Variable not in scope: tripel")

    it "does not take GHC's error in the log of a dependency that Cabal did not build for the delivered code's" $
      ended 1 "Failed to build codec-1.2.0.\nBuild log (\n/w/home/.cabal/logs/ghc-9.10.3/codec-1.2.0-4b98.log\n):\nsrc/Codec.hs:4:12: error: [GHC-88464] Variable not in scope: tripel\n\nError: [Cabal-7125]\nFailed to build codec-1.2.0 (which is required by ledger-0.1.0.0). See the build log above for details."
        `shouldBe` (Unverified, "the run's command did not end cleanly: Failed to build codec-1.2.0 (which is required by ledger-0.1.0.0). See the build log above for details.")

    it "does not blame the delivery for a toolchain the image lacks" $ do
      let (status, why) = ended 101 "error: package `demo v0.1.0` cannot be built because it requires rustc 1.99 or newer\nerror[E0658]: use of unstable library feature"
      status `shouldBe` Unverified
      why `shouldSatisfy` T.isInfixOf "newer toolchain"

    it "does not blame the delivery for a Daml SDK that is not installed, and says the test environment lacks it" $ do
      let missing = "the test environment does not have a Daml SDK that the project pins: "
      ended 1 "Source:   compiler\nSeverity: DsError\nMessage: \n\"Couldn't resolve package /w/src/main:\\nSDK_NOT_INSTALLED: target dpm-sdk version not installed.\""
        `shouldBe` (Unverified, missing <> "\"Couldn't resolve package /w/src/main:\\nSDK_NOT_INSTALLED: target dpm-sdk version not installed.\"")
      ended 1 "Error: SDK version 3.4.11 is not installed"
        `shouldBe` (Unverified, missing <> "Error: SDK version 3.4.11 is not installed")

    it "does not blame the delivery for a DAR that the repository does not hold, and says that the project may fetch it unless the run asked a host in vain" $ do
      let dar = ".lib/splice-api-token-metadata-v1-1.0.0.dar"
          lacking = "damlc: " <> dar <> ": openBinaryFile: does not exist (No such file or directory)\nSeverity: DsError\nMessage: \nFailed to build package at /w/src/main."
          unresolved = "curl: (6) Could not resolve host: github.com\n" <> lacking
          why = "the build needs " <> dar <> ", which is not in the delivered repository"
      ended 1 lacking `shouldBe` (Unverified, why <> fetchWords dar)
      ended 1 unresolved `shouldBe` (Unverified, why)
      forM_ [lacking, unresolved] $ \logText ->
        classify Offline (phase 1 logText){phaseRefused = ["github.com"]} Nothing `shouldBe` (Unverified, why <> "; the proxy refused github.com")

    it "does not blame the delivery for a DAR from outside its repository that a build lacks" $ do
      let dar = "git:github.com/example/tokens#v2?path=dars/token.dar"
      ended 1 ("damlc: \"Couldn't resolve package /w/src/app:\\nDAR_NOT_INSTALLED: " <> dar <> " is not installed. Run 'dpm install package' or 'dpm update'\\n\"\nSeverity: DsError\nMessage: \nFailed to build package at /w/src/app.")
        `shouldBe` (Unverified, "the build needs " <> dar <> remoteWords)

    it "names the DAR from outside the delivered repository at which a fetch ended, dpm's error and the host that the proxy refused, and no DAR when the fetch had them all" $ do
      let fetchEnded refused logText = classify Offline (phase 1 (T.unlines logText)){phaseRefused = refused} Nothing
          held = "installing git dar \"git:github.com/example/tokens#v2?path=dars/metadata.dar\"..."
          dar = "git:github.com/example/tokens#v2?path=dars/holding.dar"
          notFound = "Error: dar file \"dars/holding.dar\" not found at commit 0123456789abcdef0123456789abcdef01234567 in https://github.com/example/tokens; ensure the repository contains a pre-built .dar at that path"
          registry = "oci://ghcr.io/example/token:1.0.0"
          denied = "Error: HEAD \"https://ghcr.io/v2/example/token/manifests/1.0.0\": Forbidden"
          other = "Error: yaml: line 4: did not find expected key"
      fetchEnded [] [held, "installing git dar \"" <> dar <> "\"...", notFound]
        `shouldBe` (Unverified, "the build needs " <> dar <> remoteWords <> ": " <> notFound)
      fetchEnded ["ghcr.io"] ["installing dar \"" <> registry <> "\"...", denied]
        `shouldBe` (Unverified, "the build needs " <> registry <> remoteWords <> ": " <> denied <> "; the proxy refused ghcr.io")
      fetchEnded [] [held, "No opt-in components to install", other]
        `shouldBe` (Unverified, fetchUnclean <> other)

    it "names an asset of a release that a fetch did not find, and of dpm's long error the start and the cause" $ do
      let dar = "git:github.com/example/registry?asset=token-v1-1.0.0.dar&release=token-v1-1.0.0"
          cause = "asset \"token-v1-1.0.0.dar\" not found in example/registry release \"token-v1-1.0.0\": check that the release tag and the asset name both exist"
      classify Offline (phase 1 ("Error: git release asset \"" <> dar <> "\": failed to download release asset \"token-v1-1.0.0.dar\" (release \"token-v1-1.0.0\"): " <> cause)) Nothing
        `shouldBe` (Unverified, "the build needs " <> dar <> remoteWords <> ": Error: git release asset \"git:github.com/example/registry?asset=token-v1-1.0.0.…r\" (release \"token-v1-1.0.0\"): " <> cause)

    it "does not blame the delivery for a package that TypeScript did not find, also when another error stands before that one, but for a file of its own that is not there" $ do
      let missing =
            [ "[typedoc] error TS2688: Cannot find type definition file for 'node'."
            , "../src/yaml.ts:3:36 - error TS2307: Cannot find module 'yaml' or its corresponding type declarations."
            , "src/a.ts(1,8): error TS2307: Cannot find module '@acme/sdk' or its corresponding type declarations."
            , "src/a.ts(1,22): error TS2580: Cannot find name 'node:path'. Do you need to install type definitions for node? Try `npm i --save-dev @types/node`."
            ]
      map (ended 1 . ("src/a.ts(9,3): error TS7006: Parameter 'x' implicitly has an 'any' type.\n" <>)) missing
        `shouldBe` [(Unverified, "the build needs a package that it did not find: " <> line) | line <- missing]
      let ownFiles =
            "error TS2688: Cannot find type definition file for './worker.d.ts'."
              : ["src/a.ts(1,8): error TS2307: Cannot find module '" <> file <> "' or its corresponding type declarations." | file <- ["./client", "../src/client", "@/client", "~/client", "#client"]]
      map (ended 1) ownFiles `shouldBe` [(Fail, "the delivered code did not compile: " <> line) | line <- ownFiles]

    it "does not take a build tool's warning for a compiler's error or for a toolchain the image lacks" $ do
      ended 1 "w: file:///w/src/src/main/kotlin/App.kt:12:5 Variable 'x' is never used\nthe job ended with status 1"
        `shouldBe` (Unverified, "the run's command did not end cleanly: the job ended with status 1")
      ended 2 "npm warn EBADENGINE Unsupported engine {\nsrc/index.ts(3,7): error TS2322: Type 'string' is not assignable to type 'number'."
        `shouldBe` (Fail, "the delivered code did not compile: src/index.ts(3,7): error TS2322: Type 'string' is not assignable to type 'number'.")

    it "does not take a finding of Maven's checkstyle plugin for a compiler's error" $
      forM_ checkstyleFindings $ \finding ->
        ended 1 (finding <> "\n" <> checkstyleViolation)
          `shouldBe` (Unverified, "the run's command did not end cleanly: " <> checkstyleViolation)

    it "reads a log without the codes that colour it, for a compiler's error, for a build tool's warning and for the line it quotes" $ do
      let failure = "error " <> T.replicate 192 "x"
      ended 2 "\ESC[96msrc/client.ts\ESC[0m:\ESC[93m12\ESC[0m:\ESC[93m5\ESC[0m - \ESC[91merror\ESC[0m\ESC[90m TS2322: \ESC[0mType 'string' is not assignable to type 'number'."
        `shouldBe` (Fail, "the delivered code did not compile: src/client.ts:12:5 - error TS2322: Type 'string' is not assignable to type 'number'.")
      classify Offline fetched{phaseExit = Just 1, phaseLog = "[\ESC[1;33mWARNING\ESC[m] /w/src/src/main/java/App.java:[12,5] unchecked cast\n[\ESC[1;31mERROR\ESC[m] Could not resolve dependencies for project com.acme:b:jar:1.0"} Nothing
        `shouldBe` (Unverified, "the dependencies could not be downloaded: [ERROR] Could not resolve dependencies for project com.acme:b:jar:1.0")
      -- the cut at 200 characters would fall inside the code
      killed 1 (failure <> "\ESC[31m!\nTests:       1 failed, 1 total")
        `shouldBe` (Fail, "the project's own tests failed: " <> failure <> "!; docker killed a process of the run for its memory")

    it "cannot verify a run that filled the disk, whatever its log and docker say, from 95 percent on" $ do
      -- the linker writes through a memory map, which ends it with a bus error when the disk is full
      let notLinked = "error: linking with `cc` failed: exit status: 1\n  = note: ld-wrapper.sh: line 292: 22793 Bus error                  $PROG\n          collect2: error: ld returned 135 exit status\nerror: could not compile `datafusion-ffi` (lib test) due to 1 previous error"
      onDisk 95 101 notLinked `shouldBe` diskFull
      onDisk 94 101 notLinked `shouldBe` (Fail, "the delivered code did not compile: error: could not compile `datafusion-ffi` (lib test) due to 1 previous error")
      forM_ [0, 101] $ \code -> do
        onDisk 95 code twoFailed `shouldBe` diskFull
        onDisk 94 code twoFailed `shouldBe` (Fail, "the project's own tests failed: assertion failed: tries == 2")
      classify Offline fetched (Just fetched{phaseExit = Just 137, phaseOomKilled = True, phaseDiskUsed = Just 95}) `shouldBe` diskFull

    it "names the time limit or the missing tool of a run that filled the disk as well" $ do
      classify Offline fetched (Just fetched{phaseExit = Just 124, phaseTimedOut = True, phaseDiskUsed = Just 100})
        `shouldBe` (Unverified, "the run reached its time limit before it ended")
      onDisk 100 127 "sh: 1: dpm: not found" `shouldBe` (Unverified, "the test environment's image does not have a tool the run needs")

    it "passes a run that ended well on a full disk, but not one whose build step failed there" $ do
      fst (onDisk 100 0 "test result: ok. 3 passed; 0 failed; 0 ignored") `shouldBe` Pass
      onDisk 100 0 "[dfreview] build exited 2\n# pass 3\n# fail 0" `shouldBe` diskFull

    it "cannot verify a run that filled its /tmp, as the last line of its log says, unless it ended well, and names the disk first when it is full too" $ do
      let notBuilt = "error: could not compile `demo` (lib) due to 1 previous error"
          rejected = (Fail, "the delivered code did not compile: " <> notBuilt)
      ended 101 (lastly "31457 of 524288 blocks" notBuilt) `shouldBe` tmpFull
      forM_ [0, 101] $ \code -> ended code (lastly "12 of 524288 blocks" twoFailed) `shouldBe` tmpFull
      fst (ended 0 (lastly "12 of 524288 blocks" "test result: ok. 3 passed; 0 failed; 0 ignored")) `shouldBe` Pass
      onDisk 95 101 (lastly "12 of 524288 blocks" notBuilt) `shouldBe` diskFull
      -- the first of the two lines is the project's own
      ended 101 (emptied (lastly "12 of 524288 blocks" notBuilt)) `shouldBe` rejected
      -- 94 percent, what stat gives when it fails, and numbers that only the project can have printed
      forM_ ["31458 of 524288 blocks", "", "0 of 0 blocks", "1 of 18446744073709551616 blocks"] $ \free ->
        ended 101 (lastly free notBuilt) `shouldBe` rejected

    it "reads how full /tmp was from what phase 2 prints after its command, and phase 2 ends with the command's own exit code" $
      withSystemTempDirectory "dfreview-output" $ \dir -> do
        -- in place of the image's stat, for a /tmp with 12 of 524288 blocks free
        let stat = dir </> "stat"
            command = T.replace "/bin/stat" (T.pack stat) (phaseCommand "echo 'error: could not compile `demo`'; false" Test)
        TIO.writeFile stat "#!/bin/sh\necho \"$3\" | sed 's/%a/12/; s/%b/524288/'\n"
        setFileMode stat 0o755
        (code, printed, _) <- readProcessWithExitCode "sh" ["-c", T.unpack command] ""
        code `shouldBe` ExitFailure 1
        ended 1 (T.pack printed) `shouldBe` tmpFull

    it "cannot verify a run whose tool found no space under /tmp, though the last line says that /tmp is free, unless it ended well or a failed test is counted" $ do
      -- go's compiler, vet and linker
      forM_ ["compile: writing output: write $WORK/b009/_pkg_.a", "net/http: write /tmp/go-build344620426/b174/vet.cfg", "/go/pkg/tool/linux_amd64/link: mapping output file failed"] $ \what ->
        ended 1 (emptied ("# runtime\n" <> what <> ": no space left on device\nFAIL\tgithub.com/x/pkg\t[build failed]")) `shouldBe` tmpFull
      ended 1 "ERROR: Could not install packages due to an OSError: [Errno 28] No space left on device: '/tmp/pip-unpack-x1'" `shouldBe` tmpFull
      fst (ended 1 (emptied "--- FAIL: TestWAL (0.01s)\n    wal_test.go:88: write /tmp/TestWAL1234/001/seg-3: no space left on device\nFAIL\nFAIL\texample.com/indexer/wal\t0.031s")) `shouldBe` Fail
      fst (ended 0 (emptied "write /tmp/cache-1: no space left on device\ntest result: ok. 3 passed; 0 failed; 0 ignored")) `shouldBe` Pass

    it "takes neither the word ENOSPC nor another folder named tmp for a full /tmp" $ do
      fst (ended 1 (emptied "not ok 1 - writeFile retries on ENOSPC\n# pass 3\n# fail 1")) `shouldBe` Fail
      forM_ ["System limit for number of file watchers reached, watch '/tmp/app/src'", "no space left on device, write '/w/home/.npm/_cacache/tmp/3b5e'", "no space left on device, open './tmp/report.json'"] $ \what ->
        ended 1 (emptied ("Error: ENOSPC: " <> what)) `shouldBe` (Unverified, "the run's command did not end cleanly: Error: ENOSPC: " <> what)

    it "does not blame the delivery when the log shows no cause, and says of a run or a fetch that printed nothing that there was no output" $ do
      fst (ended 1 "the job ended with status 1") `shouldBe` Unverified
      ended 1 "" `shouldBe` (Unverified, "the run's command did not end cleanly: no output")
      classify Offline (phase 1 "") Nothing `shouldBe` (Unverified, fetchUnclean <> "no output")

    it "says that the build step failed when a Node build shows no cause, though the tests then passed, and quotes a line of the build, whatever the tests printed" $
      forM_ [("Build failed: no space left on device", ""), ("Missing protobuf source (tried: /w/src/protobuf)", "\n  Or set PROTOBUF_VERSION."), ("Error: no such schema: ledger.json", "\nMissing files are listed in build.log.")] $ \(line, later) ->
        ended 0 (line <> later <> "\n[dfreview] build exited 1\nSyntaxError: Unexpected end of JSON input\nconnect ECONNREFUSED 127.0.0.1:3975\nok 1 - gives the error of a refused call\n# pass 3\n# fail 0\n# duration_ms 1464.9")
          `shouldBe` (Unverified, "the project's build step did not end cleanly: " <> line)

    it "passes a run whose tests passed after a Node build that ended with 0, though it printed a compiler's error" $
      fst (ended 0 "src/a.ts(1,1): error TS1005: ';' expected.\n[dfreview] build exited 0\n# pass 3\n# fail 0") `shouldBe` Pass

    it "does not count the tests of the build before a requested script" $
      ended 0 "      Tests  1 failed | 4 passed (5)\n[dfreview] the build before this script exited 1"
        `shouldBe` (Pass, "the project's own command exited 0")

    it "passes a run that printed a compiler's warning-like line but ended cleanly" $
      fst (ended 0 "note: error[E0425] is explained in the docs\ntest result: ok. 2 passed; 0 failed; 0 ignored") `shouldBe` Pass

    it "fails a suite whose tests failed, whatever then became of its memory" $ do
      fst (ended 134 "Tests:       3 failed, 5 passed, 8 total\nFATAL ERROR: Reached heap limit Allocation failed - JavaScript heap out of memory") `shouldBe` Fail
      killed 137 "assertion failed: tries == 2\ntest result: FAILED. 4 passed; 1 failed; 0 ignored"
        `shouldBe` (Fail, "the project's own tests failed: assertion failed: tries == 2; docker killed a process of the run for its memory")
      killed 1 "failed to start the ledger: signal: killed\nFAIL\texample.com/x/ledger\t12.039s\nFAIL"
        `shouldBe` (Fail, "the project's own tests failed: failed to start the ledger: signal: killed; each package that failed with no failed test counts as one: example.com/x/ledger; docker killed a process of the run for its memory")

    it "does not blame the delivery for a run that reached its time limit or lacked a tool, though a test had failed before that" $ do
      let counted = "test result: FAILED. 4 passed; 1 failed; 0 ignored"
      classify Offline fetched (Just fetched{phaseExit = Just 124, phaseTimedOut = True, phaseLog = counted})
        `shouldBe` (Unverified, "the run reached its time limit before it ended")
      ended 127 counted
        `shouldBe` (Unverified, "the test environment's image does not have a tool the run needs")

    it "passes a run that ended well, though docker reports a memory kill in it" $
      fst (killed 0 "test result: ok. 3 passed; 0 failed; 0 ignored") `shouldBe` Pass

    it "takes a memory kill from docker's report, not from the exit code or the word Killed" $ do
      fst (ended 0 "allocator: out of memory, as the test expects\ntest result: ok. 3 passed; 0 failed; 0 ignored") `shouldBe` Pass
      killed 137 "Killed" `shouldBe` (Unverified, "the run was stopped when it used all the memory one container has")
      killed 101 "error: could not compile `demo` (lib)" `shouldBe` (Unverified, "the run was stopped when it used all the memory one container has")
      ended 137 "Killed" `shouldBe` (Unverified, "the run's command did not end cleanly: Killed")

    it "says that a tool ran out of memory when the tool says so, unless a compiler rejected the code" $ do
      let heapFull = "FATAL ERROR: Reached heap limit Allocation failed - JavaScript heap out of memory"
          rejected = "src/a.ts(1,1): error TS1005: ';' expected."
      forM_ [heapFull, "java.lang.OutOfMemoryError: Java heap space", "fork/exec /go/pkg/tool/linux_amd64/compile: cannot allocate memory", "bash: fork: Cannot allocate memory"] $ \line ->
        ended 134 line `shouldBe` (Unverified, "a tool ran out of memory during the run: " <> line)
      -- the build's memory comes before the node that the tests after it lacked
      ended 1 (heapFull <> "\n[dfreview] build exited 134\n  ● ledger › submits\n\n    connect ECONNREFUSED 127.0.0.1:3975\n\nTests:       1 failed, 1 passed, 2 total")
        `shouldBe` (Unverified, "a tool ran out of memory during the run: " <> heapFull)
      ended 1 (heapFull <> "\n" <> rejected) `shouldBe` (Fail, "the delivered code did not compile: " <> rejected)

    it "does not say so of a JVM that could start no more threads, since the limit of processes gives that error too" $ do
      let noThread = "java.lang.OutOfMemoryError: unable to create native thread: possibly out of memory or process/resource limits reached"
      ended 1 noThread `shouldBe` (Unverified, "the run's command did not end cleanly: " <> noThread)

    it "names what a failed run needed when no failed test is counted, though no node where LocalNet serves it" $ do
      ended 1 "connecting to localhost:5012\nconnection refused"
        `shouldBe` (Unverified, "the run's command needs a running Canton node, which the test environment does not provide: connecting to localhost:5012")
      ended 1 "connection refused\nwhile connecting to localhost:5012"
        `shouldBe` (Unverified, "the run's command needs a running Canton node, which the test environment does not provide: while connecting to localhost:5012")
      let nodes = ["127.0.0.1:" <> node <> port | node <- ["2", "3", "4"], port <- ["901", "902", "903", "961", "975"]]
          services = ["canton/10.233.1.11:3975", "splice:5012", "nginx:2000", "nginx:3000", "nginx:4000"]
          loopback = ["127.0.0.1:5012", "127.0.0.1:5014", "::1:3975", "[::1]:3975", "ipv6:%5B::1%5D:3975", "/[0:0:0:0:0:0:0:1]:3975", "localhost/[0:0:0:0:0:0:0:1]:3975", "localhost/<unresolved>:3975"]
      forM_ (nodes <> services <> loopback) $ \address ->
        snd (endedOn Localnet 1 ("java.net.ConnectException: Connection refused: " <> address)) `shouldSatisfy` T.isPrefixOf "the run's command did not end cleanly: "

    it "names the build step and what it needed when a Node build failed and the tests then passed, and passes a run that ended well whatever its log says it needed" $ do
      let noFonts = "Error: getaddrinfo EAI_AGAIN fonts.example.org"
          built exit = ended 0 (noFonts <> "\n[dfreview] build exited " <> exit <> "\n# pass 3\n# fail 0")
      built "1" `shouldBe` (Unverified, "the project's build step needs the network, which the test environment does not provide: " <> noFonts)
      fst (built "0") `shouldBe` Pass

    it "tells a run each of whose failed tests lacked a node from any other unverified run" $ do
      let lacked = localnetNeedOf . snd . ended 1
      lacked "  ● ledger › submits\n\n    connect ECONNREFUSED 127.0.0.1:3975\n\nTests:       1 failed, 1 passed, 2 total" `shouldBe` Just "a running Canton node"
      lacked "  ● ledger › submits\n\n    Cannot connect to the Docker daemon at unix:///var/run/docker.sock\n\nTests:       1 failed, 1 passed, 2 total" `shouldBe` Nothing
      lacked "connecting to localhost:5012\nconnection refused" `shouldBe` Nothing

    it "counts a running service among what a LocalNet can give, as Rust says no more of a node that refused its connection" $ do
      let recorded =
            T.unlines
              [ "failures:"
              , ""
              , "---- tests::submits_a_command stdout ----"
              , ""
              , "thread 'tests::submits_a_command' (119) panicked at src/lib.rs:10:40:"
              , "called `Result::unwrap()` on an `Err` value: Os { code: 111, kind: ConnectionRefused, message: \"Connection refused\" }"
              , ""
              , "---- tests::opens_the_wallet stdout ----"
              , ""
              , "thread 'tests::opens_the_wallet' (118) panicked at src/lib.rs:14:39:"
              , "the participant at 127.0.0.1:3975 did not answer: Os { code: 111, kind: ConnectionRefused, message: \"Connection refused\" }"
              , "note: run with `RUST_BACKTRACE=1` environment variable to display a backtrace"
              , ""
              , "---- tests::submits_through_the_client stdout ----"
              , "Error: \"could not submit the command to 127.0.0.1:3975: Connection refused (os error 111)\""
              , ""
              , "failures:"
              , "    tests::opens_the_wallet"
              , "    tests::submits_a_command"
              , "    tests::submits_through_the_client"
              , ""
              , "test result: FAILED. 2 passed; 3 failed; 0 ignored; 0 measured; 0 filtered out; finished in 0.00s"
              ]
      localnetNeedOf (snd (ended 101 recorded)) `shouldBe` Just "a running service"

    it "fails code that does not compile, though its source names what the test environment does not have" $
      fst (ended 2 "src/client.ts(12,5): error TS2322: Type 'string' is not assignable to type 'number'.\n12     if (err.code === 'ENOTFOUND') {") `shouldBe` Fail

    it "cannot verify cargo tests that each failed where a node did not answer, unless they ran on a LocalNet that serves it" $ do
      let noScan =
            T.unlines
              [ "failures:"
              , "---- registry_info stdout ----"
              , "thread 'registry_info' panicked at tests/live.rs:51:9:"
              , "error sending request for url (http://scan.localhost:4000/registry/metadata/v1/info)"
              , "---- holdings stdout ----"
              , "thread 'holdings' panicked at tests/live.rs:70:9:"
              , "error sending request for url (http://scan.localhost:4000/registry/holdings/v1/list)"
              , "failures:"
              , "test result: FAILED. 1 passed; 2 failed; 0 ignored"
              , "successes:"
              , "---- rounds_amounts stdout ----"
              , "rounded 3 amounts"
              , "test result: ok. 1 passed; 0 failed; 0 ignored"
              ]
      ended 101 noScan
        `shouldBe` (Unverified, "the project's own tests need a running Canton node, which the test environment does not provide: error sending request for url (http://scan.localhost:4000/registry/metadata/v1/info)")
      fst (endedOn Localnet 101 noScan) `shouldBe` Fail
      fst (endedOn Localnet 101 "failures:\n---- holdings stdout ----\nread 2 holdings from http://scan.localhost:4000\nno participant answered at localhost:6865: connection refused\nfailures:\ntest result: FAILED. 0 passed; 1 failed; 0 ignored") `shouldBe` Unverified

    it "cannot verify go packages that each stopped when they found no Docker, and says that it was before their first test only where the log shows it" $ do
      let codec = "ok  \texample.com/x/codec\t0.012s\n"
          verboseCodec = "=== RUN   TestCodec\n--- PASS: TestCodec (0.00s)\n" <> codec
          needing said = (Unverified, "the project's own tests need Docker, which the test environment does not provide; " <> said)
      ended 1 (noDocker "admin" <> verboseCodec) `shouldBe` needing "1 package stopped before its first test: example.com/x/admin"
      ended 1 (verboseCodec <> foldMap noDocker ["admin", "ledger", "topology", "wallet"])
        `shouldBe` needing "4 packages stopped before their first test: example.com/x/admin, example.com/x/ledger, example.com/x/topology and 1 more"
      -- a log without -v gives the start of no test, and in the other one a test of the package had started
      forM_ [codec, verboseCodec <> "=== RUN   TestAdmin\n"] $ \printed ->
        ended 1 (printed <> noDocker "admin") `shouldBe` needing "1 package stopped with no failed test: example.com/x/admin"
      ended 1 (verboseCodec <> "=== RUN   TestAdmin\n" <> noDocker "admin" <> noDocker "ledger")
        `shouldBe` needing "2 packages stopped with no failed test: example.com/x/admin and example.com/x/ledger"
      -- beside a failed test of another package that needed Docker too
      ended 1 ("=== RUN   TestPing\n    ping_test.go:9: Cannot connect to the Docker daemon at unix:///var/run/docker.sock\n--- FAIL: TestPing (0.00s)\nFAIL\nFAIL\texample.com/x/ping\t0.014s\n" <> noDocker "admin")
        `shouldBe` needing "1 package stopped before its first test: example.com/x/admin"
      snd (killed 1 (noDocker "admin")) `shouldSatisfy` T.isSuffixOf "example.com/x/admin; docker killed a process of the run for its memory"

    it "names the first three go packages that failed with no failed test, and none whose own test failed" $ do
      let failing = ["--- FAIL: TestTwo (0.00s)", "    two_test.go:9: got 1, want 2", "FAIL", "FAIL\texample.com/x/codec\t0.014s"]
          stopping package = ["panic: open testdata/ledger.json: no such file or directory", "FAIL\texample.com/x/" <> package <> "\t0.039s"]
          saidOf packages = snd (ended 1 (T.unlines (failing <> concatMap stopping packages)))
          own = "the project's own tests failed: TestTwo: two_test.go:9: got 1, want 2"
          naming packages = own <> "; each package that failed with no failed test counts as one: " <> packages
      map saidOf [[], ["a"], ["a", "b", "c", "d", "e"]]
        `shouldBe` [own, naming "example.com/x/a", naming "example.com/x/a, example.com/x/b, example.com/x/c and 2 more"]

    it "fails a go test that failed for a reason of its own, though its package printed a need" $ do
      let logged =
            T.unlines
              [ "2026/12/17 10:00:00 Cannot connect to the Docker daemon at unix:///var/run/docker.sock, using the in-memory ledger"
              , "--- FAIL: TestParse (0.00s)"
              , "    parse_test.go:12: got 1, want 2"
              , "2026/12/17 10:00:01 Cannot connect to the Docker daemon at unix:///var/run/docker.sock, nothing to stop"
              , "FAIL"
              , "FAIL\texample.com/go-daml/pkg/codec\t0.031s"
              ]
      fst (ended 1 logged) `shouldBe` Fail

    it "fails a go test that failed for a reason of its own before or after a subtest that needed a node" $ do
      let own = ["    ledger_test.go:31: got 2 parties, want 3"]
          subtest = ["    --- FAIL: TestLedger/submit (0.00s)", "        ledger_test.go:20: dial tcp 127.0.0.1:3975: connect: connection refused"]
          logged ls = T.unlines (["--- FAIL: TestLedger (0.01s)"] <> ls <> ["FAIL", "FAIL\texample.com/x/ledger\t0.014s"])
      fst (ended 1 (logged (own <> subtest))) `shouldBe` Fail
      fst (ended 1 (logged (subtest <> own))) `shouldBe` Fail

    it "cannot verify a go test that failed only through a subtest that needed a node, nor one after it that needed it too, and fails one before it that printed nothing" $ do
      let ledger =
            [ "--- FAIL: TestLedger (0.01s)"
            , "    --- FAIL: TestLedger/submit (0.00s)"
            , "        ledger_test.go:20: dial tcp 127.0.0.1:3975: connect: connection refused"
            , "--- FAIL: TestRounds (0.00s)"
            , "    rounds_test.go:9: "
            , "        \tError:      \tReceived unexpected error:"
            , "        \t            \tdial tcp 127.0.0.1:3975: connect: connection refused"
            , "FAIL"
            , "FAIL\texample.com/x/ledger\t0.014s"
            ]
      fst (ended 1 (T.unlines ledger)) `shouldBe` Unverified
      fst (ended 1 (T.unlines ("--- FAIL: TestParse (0.00s)" : ledger))) `shouldBe` Fail

    it "cannot verify go test -v's tests that each printed that a LocalNet port refused them" $ do
      let verbose =
            T.unlines
              [ "=== RUN   TestSubmit"
              , "    ledger_test.go:20: dial tcp 127.0.0.1:3975: connect: connection refused"
              , "--- FAIL: TestSubmit (0.00s)"
              , "=== RUN   TestParties"
              , "=== RUN   TestParties/list"
              , "=== RUN   TestParties/list/all"
              , "    ledger_test.go:41: dial tcp 127.0.0.1:3975: connect: connection refused"
              , "--- FAIL: TestParties (0.00s)"
              , "    --- FAIL: TestParties/list (0.00s)"
              , "        --- FAIL: TestParties/list/all (0.00s)"
              , "=== RUN   TestRounds"
              , "--- PASS: TestRounds (0.00s)"
              , "FAIL"
              , "FAIL\texample.com/sdk/ledger\t0.014s"
              ]
      ended 1 verbose
        `shouldBe` (Unverified, "the project's own tests need a running Canton node, which the test environment does not provide: ledger_test.go:20: dial tcp 127.0.0.1:3975: connect: connection refused")

    it "fails a go test -v test that failed for a reason of its own, or that printed nothing, whatever a passing subtest or another goroutine while it was paused said" $ do
      let own =
            T.unlines
              [ "=== RUN   TestParties"
              , "=== RUN   TestParties/list"
              , "    ledger_test.go:41: dial tcp 127.0.0.1:3975: connect: connection refused"
              , "=== NAME  TestParties"
              , "    ledger_test.go:52: got 2 parties, want 3"
              , "--- FAIL: TestParties (0.01s)"
              , "    --- FAIL: TestParties/list (0.00s)"
              , "teardown: Cannot connect to the Docker daemon at unix:///var/run/docker.sock"
              , "FAIL\texample.com/sdk/ledger\t0.014s"
              ]
          silent =
            T.unlines
              [ "=== RUN   TestParties"
              , "=== PAUSE TestParties"
              , "watcher: dial tcp 127.0.0.1:3975: connect: connection refused"
              , "=== CONT  TestParties"
              , "=== RUN   TestParties/probe"
              , "    ledger_test.go:41: dial tcp 127.0.0.1:3975: connect: connection refused, so the stub answers"
              , "--- FAIL: TestParties (0.01s)"
              , "    --- PASS: TestParties/probe (0.00s)"
              , "FAIL\texample.com/sdk/ledger\t0.014s"
              ]
      fst (ended 1 own) `shouldBe` Fail
      fst (ended 1 silent) `shouldBe` Fail

    it "cannot verify a workspace's vitest tests that each could not reach a LocalNet port, in vitest's colours" $ do
      let failedTest name = "packages/ledger test: \ESC[31m\ESC[1m\ESC[7m FAIL \ESC[27m\ESC[22m\ESC[39m test/ledger.test.ts\ESC[2m > \ESC[22mledger\ESC[2m > \ESC[22m" <> name
          workspace =
            T.unlines
              [ "packages/ledger test: \ESC[31m⎯⎯⎯⎯⎯⎯⎯\ESC[1m\ESC[7m Failed Tests 2 \ESC[27m\ESC[22m⎯⎯⎯⎯⎯⎯⎯\ESC[39m"
              , failedTest "submits"
              , "packages/codec test:  Test Files  1 passed (1)"
              , failedTest "closes"
              , "packages/ledger test: \ESC[31m\ESC[1mError\ESC[22m: connect ECONNREFUSED 127.0.0.1:3975\ESC[39m"
              , "packages/codec test:       Tests  3 passed (3)"
              , "packages/ledger test: \ESC[31m\ESC[2m⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯[1/1]⎯\ESC[22m\ESC[39m"
              , "packages/ledger test:       Tests  2 failed | 1 passed (3)"
              ]
      ended 1 workspace
        `shouldBe` (Unverified, "the project's own tests need a running Canton node, which the test environment does not provide: Error: connect ECONNREFUSED 127.0.0.1:3975")

    it "cannot verify jest tests that each could not reach a LocalNet port, whatever jest warned of and a file's console printed" $ do
      let jest =
            T.unlines
              [ "● Validation Warning:"
              , "  Unknown option \"testTimeouts\" with value 10000 was found."
              , "● Deprecation Warning:"
              , "  Option \"testURL\" was replaced by passing the URL via \"testEnvironmentOptions.url\"."
              , "FAIL test/ledger.test.ts"
              , "  ● Console"
              , "    console.warn"
              , "      CANTON_TOKEN not set; the live ledger test returns early"
              , "  ● ledger › submits"
              , ""
              , "    connect ECONNREFUSED 127.0.0.1:3975"
              , ""
              , "  ● Console › closes"
              , ""
              , "    connect ECONNREFUSED 127.0.0.1:3975"
              , ""
              , "Tests:       2 failed, 1 passed, 3 total"
              ]
      ended 1 jest
        `shouldBe` (Unverified, "the project's own tests need a running Canton node, which the test environment does not provide: connect ECONNREFUSED 127.0.0.1:3975")

    it "fails a Daml script that failed for a reason of its own beside jest tests that each lacked a node, though jest repeated their reports" $ do
      let repeated =
            T.unlines
              [ "FAIL test/ledger.test.ts"
              , "  ● ledger › submits"
              , "    connect ECONNREFUSED 127.0.0.1:3975"
              , "Summary of all failing tests"
              , "FAIL test/ledger.test.ts"
              , "  ● ledger › submits"
              , "    connect ECONNREFUSED 127.0.0.1:3975"
              , "Test Suites: 1 failed, 24 passed, 25 total"
              , "Tests:       1 failed, 80 passed, 81 total"
              , "daml/Main.daml:setup: ok, 2 active contracts, 3 transactions."
              , "daml/Main.daml:transfer: failed"
              , "  Script execution failed on commit at Main:42:5:"
              , "    Aborted:  expected 3 holdings, got 2"
              ]
      fst (ended 1 repeated) `shouldBe` Fail

    it "fails a test for its own check, though its name, its source or its stack trace holds the words of a need" $ do
      let cargo =
            [ "failures:"
            , "---- canton::participant_unavailable stdout ----"
            , "thread 'canton::participant_unavailable' (8123) panicked at src/canton.rs:40:9:"
            , "assertion failed: tries == 2"
            , "test result: FAILED. 4 passed; 1 failed; 0 ignored"
            ]
          go =
            [ "--- FAIL: TestSubmit (0.00s)"
            , "    --- FAIL: TestSubmit/participant-unavailable (0.00s)"
            , "        unreachable_test.go:40: "
            , "            \tError Trace:\t/w/src/participant/unreachable_test.go:40"
            , "            \tError:      \tNot equal: "
            , "            \t            \texpected: 2"
            , "            \t            \tactual  : 3"
            , "            \tTest:       \tTestSubmit/participant-unavailable"
            , "FAIL\texample.com/x/client\t0.014s"
            ]
          pytest =
            [ "=================================== FAILURES ==================================="
            , "_____________________ test_submit[participant-unavailable] _____________________"
            , "    server.refuse('connect ECONNREFUSED 127.0.0.1:3975')"
            , ">       assert tries == 2  # the participant stays unavailable"
            , "E       assert 3 == 2"
            , "============================== 1 failed in 0.12s ==============================="
            ]
          vitest =
            [ " FAIL  test/participant-unavailable.test.ts > client > gives up when the participant is unavailable"
            , "AssertionError: expected 3 to be 2 // Object.is equality"
            , " ❯ test/participant-unavailable.test.ts:9:17"
            , "      8|   server.refuse('connect ECONNREFUSED 127.0.0.1:3975')"
            , "      9|   expect(tries).toBe(2)"
            , "      Tests  1 failed (1)"
            ]
          jest =
            [ "  ● client › gives up when the participant is unavailable"
            , "    expect(received).toBe(expected) // Object.is equality"
            , "       8 |   server.refuse('connect ECONNREFUSED 127.0.0.1:3975')"
            , "    >  9 |   expect(tries).toBe(2) // the participant stays unavailable"
            , "      at Object.<anonymous> (test/participant-unavailable.test.ts:9:17)"
            , "PASS test/participant/unavailable.test.ts"
            , "Tests:       1 failed, 1 passed, 2 total"
            ]
      map (fst . ended 1 . T.unlines) [cargo, go, pytest, vitest, jest] `shouldBe` replicate 5 Fail

    it "fails a vitest or jest test file that failed outside its tests for a reason of its own, beside a test that lacked a node, and cannot verify one that lacked a node too" $ do
      let vitest =
            T.unlines
              [ " FAIL  test/codec.test.ts [ test/codec.test.ts ]"
              , "ReferenceError: amount is not defined"
              , "⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯[1/2]⎯"
              , " FAIL  test/ledger.test.ts > ledger > submits"
              , "Error: connect ECONNREFUSED 127.0.0.1:3975"
              , "⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯[2/2]⎯"
              , " Test Files  2 failed (2)"
              , "      Tests  1 failed | 4 passed (5)"
              ]
          jest =
            T.unlines
              [ "FAIL test/codec.test.ts"
              , "  ● Test suite failed to run"
              , "    Cannot find module './amount' from 'test/codec.test.ts'"
              , "FAIL test/participant/unavailable.test.ts"
              , "  ● participant › comes back"
              , "    connect ECONNREFUSED 127.0.0.1:3975"
              , "Tests:       1 failed, 4 passed, 5 total"
              ]
      fst (ended 1 vitest) `shouldBe` Fail
      fst (ended 1 jest) `shouldBe` Fail
      fst (ended 1 (T.replace "ReferenceError: amount is not defined" "Error: connect ECONNREFUSED 127.0.0.1:3975" vitest)) `shouldBe` Unverified

    it "cannot verify pytest tests that each could not reach a LocalNet port, though a long name left its line one underscore on each side" $ do
      let refused = "E       aiohttp.client_exceptions.ClientConnectorError: Cannot connect to host localhost:3975 ssl:default [Connect call failed ('127.0.0.1', 3975)]"
          live =
            T.unlines
              [ "==================================== ERRORS ===================================="
              , "_________________________ ERROR at setup of test_rounds _________________________"
              , refused
              , "tests/test_live.py:5: ClientConnectorError"
              , "=================================== FAILURES ==================================="
              , "_________________________________ test_submit __________________________________"
              , ">       await ledger.submit(command)"
              , refused
              , "tests/test_live.py:9: ClientConnectorError"
              , "_ TestTransfer.test_closes[alice-app_provider_localnet-localparty-1-0.0000000001] _"
              , ">       await ledger.close()"
              , "_ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _"
              , refused
              , "tests/test_live.py:13: ClientConnectorError"
              , "_________________________________ test_balance _________________________________"
              , ">       assert balance is not None"
              , "E       assert None is not None"
              , "tests/test_live.py:17: AssertionError"
              , "------------------------------ Captured log call -------------------------------"
              , "WARNING  ledger:client.py:12 Cannot connect to host localhost:3975 ssl:default"
              , "_________________________________ test_parties _________________________________"
              , "  + Exception Group Traceback (most recent call last):"
              , "    | aiohttp.client_exceptions.ClientConnectorError: Cannot connect to host localhost:3975 ssl:default"
              , "==================================== PASSES ===================================="
              , "_________________________________ test_amount __________________________________"
              , "----------------------------- Captured stdout call -----------------------------"
              , "parsed 3 amounts"
              , "==================== 4 failed, 1 passed, 1 error in 0.12s ======================"
              ]
      ended 1 live
        `shouldBe` (Unverified, "the project's own tests need a running Canton node, which the test environment does not provide: " <> refused)

    it "cannot verify mocha tests that each lacked a node, a failed hook among them" $ do
      let mocha =
            T.unlines
              [ "  1 passing (25ms)"
              , "  2 failing"
              , ""
              , "  1) ledger"
              , "       submits through the client:"
              , "     Error: could not submit the command"
              , "      at Context.submit (test/ledger.spec.js:4:77)"
              , "     Caused by: Error: connect ECONNREFUSED 127.0.0.1:3975"
              , ""
              , "  2) wallet"
              , "       \"before all\" hook for \"opens\":"
              , "     Error: connect ECONNREFUSED 127.0.0.1:3975"
              ]
      ended 1 mocha
        `shouldBe` (Unverified, "the project's own tests need a running Canton node, which the test environment does not provide: Caused by: Error: connect ECONNREFUSED 127.0.0.1:3975")

    it "cannot verify node --test tests that each lacked a node, one of them cancelled when its suite's hook failed" $ do
      let node =
            T.unlines
              [ "✖ submits through the client (6.982147ms)"
              , "▶ wallet"
              , "  ✖ opens"
              , "✖ wallet (13.349628ms)"
              , "ℹ pass 0"
              , "ℹ fail 1"
              , "ℹ cancelled 1"
              , ""
              , "✖ failing tests:"
              , ""
              , "test at test/ledger.test.js:8:1"
              , "✖ submits through the client (6.982147ms)"
              , "  Error: could not submit the command"
              , "      at TestContext.submit (file:///w/repo/test/ledger.test.js:4:77) {"
              , "    [cause]: Error: connect ECONNREFUSED 127.0.0.1:3975"
              , "  }"
              , ""
              , "test at test/ledger.test.js:13:3"
              , "✖ opens"
              , "  'test did not finish before its parent and was cancelled'"
              , ""
              , "test at test/ledger.test.js:11:1"
              , "✖ wallet (13.349628ms)"
              , "  Error: connect ECONNREFUSED 127.0.0.1:3975"
              ]
      ended 1 node
        `shouldBe` (Unverified, "the project's own tests need a running Canton node, which the test environment does not provide: [cause]: Error: connect ECONNREFUSED 127.0.0.1:3975")

    it "cannot verify Maven tests that each lacked a node or credentials, one of them an error and one a failure" $ do
      let maven =
            T.unlines
              [ "[ERROR] com.acme.LedgerTest.submitsThroughTheClient -- Time elapsed: 0.006 s <<< ERROR!"
              , "java.lang.IllegalStateException: could not submit the command"
              , "\tat com.acme.LedgerTest.submitsThroughTheClient(LedgerTest.java:18)"
              , "Caused by: " <> nodeRefused
              , ""
              , "[ERROR] com.acme.LedgerTest.closes -- Time elapsed: 0.004 s <<< FAILURE!"
              , "org.opentest4j.AssertionFailedError: CANTON_TOKEN is not set ==> expected: not <null>"
              , ""
              , "[ERROR] Tests run: 3, Failures: 1, Errors: 1, Skipped: 0"
              ]
      ended 1 maven
        `shouldBe` (Unverified, "the project's own tests need a running Canton node, which the test environment does not provide: Caused by: " <> nodeRefused)

    it "cannot verify Gradle tests that each lacked a node, a class that failed before its tests among them" $ do
      let gradle =
            T.unlines
              [ "LedgerTest > submitsThroughTheClient() FAILED"
              , "    java.lang.IllegalStateException: could not submit the command"
              , "        at com.acme.LedgerTest.submitsThroughTheClient(LedgerTest.java:18)"
              , ""
              , "        Caused by:"
              , "        " <> nodeRefused
              , ""
              , "WalletTest > initializationError FAILED"
              , "    io.grpc.StatusRuntimeException: UNAVAILABLE: io exception"
              , ""
              , "        Caused by:"
              , "        " <> nodeRefused
              , ""
              , "2 tests completed, 2 failed"
              ]
      ended 1 gradle
        `shouldBe` (Unverified, "the project's own tests need a running Canton node, which the test environment does not provide: " <> nodeRefused)

    it "cannot verify ScalaTest tests that each lacked a node or the network, a suite that stopped among them" $ do
      let scala =
            T.unlines
              [ "[info] LedgerSpec:"
              , "[info] - should submit through the client *** FAILED ***"
              , "[info]   java.lang.IllegalStateException: could not submit the command"
              , "[info]   ..."
              , "[info]   Cause: " <> nodeRefused
              , "[info]   ..."
              , "[info] com.acme.RegistrySpec *** ABORTED ***"
              , "[info]   java.net.UnknownHostException: registry.example.com: Name or service not known"
              , "[info]   ..."
              , "[info] Suites: completed 1, aborted 1"
              , "[info] Tests: succeeded 1, failed 1, canceled 0, ignored 0, pending 0"
              ]
      ended 1 scala
        `shouldBe` (Unverified, "the project's own tests need a running Canton node, which the test environment does not provide: Cause: " <> nodeRefused)

    let rejected = "src/client.ts(12,5): error TS2322: Type 'string' is not assignable to type 'number'."
        lackedNode = "⎯⎯⎯⎯⎯⎯⎯ Failed Tests 1 ⎯⎯⎯⎯⎯⎯⎯\n FAIL  test/ledger.test.ts > ledger > submits\nError: connect ECONNREFUSED 127.0.0.1:3975\n      Tests  1 failed | 4 passed (5)"

    it "fails a Node build that does not compile, though the tests after it each lacked a node" $
      ended 1 ("[dfreview] build exited 0\n" <> rejected <> "\n[dfreview] build exited 2\n" <> lackedNode)
        `shouldBe` (Fail, "the delivered code did not compile: " <> rejected)

    it "cannot verify tests that each lacked a node after a Node build that failed without a compiler's error, or that ended well in spite of one, and says when docker killed a process of the run" $ do
      fst (ended 1 ("Error: getaddrinfo EAI_AGAIN fonts.example.org\n[dfreview] build exited 1\nstdout | test/config.test.ts > config > rejects a broken file\nSyntaxError: Unexpected end of JSON input\n" <> lackedNode)) `shouldBe` Unverified
      fst (ended 1 (rejected <> "\n[dfreview] build exited 0\n" <> lackedNode)) `shouldBe` Unverified
      killed 1 (rejected <> "\n[dfreview] build exited 0\n" <> lackedNode)
        `shouldBe` (Unverified, "the project's own tests need a running Canton node, which the test environment does not provide: Error: connect ECONNREFUSED 127.0.0.1:3975; docker killed a process of the run for its memory")
      killed 1 ("Killed\n[dfreview] build exited 137\n" <> lackedNode)
        `shouldBe` (Unverified, "the run was stopped when it used all the memory one container has")

    it "cannot verify the failed tests of two runners in one log when each lacked a node" $ do
      let cargo = "failures:\n---- holdings stdout ----\nerror sending request for url (http://scan.localhost:4000/registry/holdings/v1/list)\nfailures:\ntest result: FAILED. 0 passed; 1 failed; 0 ignored\n"
          jest = "FAIL test/ledger.test.ts\n  ● ledger › submits\n    connect ECONNREFUSED 127.0.0.1:3975\nTests:       1 failed, 1 total\n"
      fst (ended 1 (cargo <> jest)) `shouldBe` Unverified

    it "fails tests that a summary counts with no report of their own, whatever the log says they needed" $
      fst (ended 1 "Cannot connect to the Docker daemon at unix:///var/run/docker.sock\nTests:       2 failed, 2 total") `shouldBe` Fail

    it "names the first three tests that failed for a reason of their own, each with its error and cut to 150 characters, and says how many more failed" $ do
      let report (name, failure) = " FAIL  a.test.ts > " <> name <> "\n" <> failure <> "\n⎯⎯⎯⎯\n"
          said failures = ended 1 (foldMap report failures <> "      Tests  " <> T.pack (show (length failures)) <> " failed | 4 passed")
          named failures = (Fail, "the project's own tests failed: " <> T.intercalate "; " failures)
          refused = ("submits", "Error: connect ECONNREFUSED 127.0.0.1:3975")
          own = [("a", "2 == 3"), ("b", "3 == 4"), ("c", "4 == 5"), ("d", "5 == 6"), ("e", "6 == 7")]
          firstThree = ["a.test.ts > a: 2 == 3", "a.test.ts > b: 3 == 4", "a.test.ts > c: 4 == 5"]
      said [refused, ("a", "2 == 3")] `shouldBe` named ["a.test.ts > a: 2 == 3", "and 1 more"]
      said (take 3 own) `shouldBe` named firstThree
      said own `shouldBe` named (firstThree <> ["and 2 more"])
      -- go counts the test that holds the failed one too
      ended 1 "=== RUN   TestRounds\n=== RUN   TestRounds/up\n    rounds_test.go:20: got 1, want 2\n--- FAIL: TestRounds (0.00s)\n    --- FAIL: TestRounds/up (0.00s)\nFAIL\nFAIL\texample.com/x/rounds\t0.014s\n"
        `shouldBe` named ["TestRounds/up: rounds_test.go:20: got 1, want 2", "and 1 more"]
      said [("a", T.replicate 200 "x")] `shouldBe` named ["a.test.ts > a: " <> T.replicate 134 "x" <> "…"]

    it "names once a test that Gradle tried three times, and then the other that failed" $ do
      let failing test failure = "LedgerTest > " <> test <> "() FAILED\n    java.lang.AssertionError: " <> failure <> "\n\n"
      ended 1 (T.replicate 3 (failing "transfers" "expected:<1> but was:<2>") <> failing "balances" "expected:<3> but was:<4>" <> "5 tests completed, 4 failed\n")
        `shouldBe` (Fail, "the project's own tests failed: LedgerTest > transfers(): java.lang.AssertionError: expected:<1> but was:<2>; LedgerTest > balances(): java.lang.AssertionError: expected:<3> but was:<4>")

    it "says how many tests past the third a go test without -v names, beside a package that failed with no failed test" $ do
      let failing name = "--- FAIL: " <> name <> " (0.00s)\n    rounds_test.go:9: got 1, want 2\n"
      ended 1 (foldMap failing ["TestA", "TestB", "TestC", "TestD"] <> "FAIL\nFAIL\texample.com/x/rounds\t0.014s\npanic: open testdata/ledger.json: no such file or directory\nFAIL\texample.com/x/ledger\t0.039s\n")
        `shouldBe` (Fail, "the project's own tests failed: TestA: rounds_test.go:9: got 1, want 2; TestB: rounds_test.go:9: got 1, want 2; TestC: rounds_test.go:9: got 1, want 2; and 1 more; each package that failed with no failed test counts as one: example.com/x/ledger")

    it "quotes the log's last error when no report gives a failed test with its error, as of MUnit or of a go test that panicked" $ do
      let logs =
            [ "==> X FeeSuite.counts  0.039s munit.ComparisonFailException: src/test/scala/FeeSuite.scala:3\n[error] Failed: Total 1, Failed 1, Errors 0, Passed 0"
            , "--- FAIL: TestCounts (0.00s)\npanic: runtime error: index out of range [3] with length 3\nFAIL\texample.com/x/ledger\t0.039s"
            ]
      forM_ logs $ \logText -> ended 1 logText `shouldBe` (Fail, "the project's own tests failed: " <> failLine logText)

    -- Ten seconds is far above what reading these three logs takes, and far
    -- below what reading a shared line again for each failed test takes.
    it "reads once the lines that many failed tests share, so that a log takes a time that grows with its length" $ do
      let shared = replicate 5000 "x" <> ["connect ECONNREFUSED 127.0.0.1:3975"]
          vitest = T.unlines (replicate 5000 " FAIL  a.test.ts > t" <> shared <> ["      Tests  5000 failed (5000)"])
          go = T.unlines ("=== RUN   T" : shared <> replicate 5000 "--- FAIL: T (0.00s)" <> ["FAIL\texample.com/x\t0.1s"])
          nested = T.unlines ([T.replicate n " " <> "--- FAIL: T (0.00s)" | n <- [0 .. 3999]] <> [T.replicate 4000 " " <> "connect ECONNREFUSED 127.0.0.1:3975", "FAIL\texample.com/x\t0.1s"])
      timeout 10_000_000 (evaluate (all ((== Unverified) . fst . ended 1) [vitest, go, nested])) `shouldReturn` Just True

    it "cannot verify a test that LocalNet refused for want of credentials, or one whose assertion holds the refusal it met, and fails one that names a LocalNet port for a reason of its own" $ do
      let failing failure = " FAIL  test/ledger.test.ts > ledger > submits\n" <> failure <> "\n      Tests  1 failed (1)"
      fst (endedOn Localnet 1 (failing "Error: 401 Unauthorized at http://localhost:3975/v2/state/ledger-end")) `shouldBe` Unverified
      fst (ended 1 (failing "AssertionError: expected Error: connect ECONNREFUSED 127.0.0.1:3975 to be null")) `shouldBe` Unverified
      fst (ended 1 (failing "AssertionError: expected 'http://localhost:3975' to be 'http://localhost:2975'")) `shouldBe` Fail

  describe "recordedCounts" $ do
    let counted = recorded . phase 1
        recorded run = recordedCounts (snd (classify Offline (phase 0 "ok") (Just run))) run
        passing = "=== RUN   TestCodec\n--- PASS: TestCodec (0.00s)\nok  \texample.com/x/codec\t0.012s\n"
        failing = "=== RUN   TestPing\n    ping_test.go:9: Cannot connect to the Docker daemon at unix:///var/run/docker.sock\n--- FAIL: TestPing (0.00s)\nFAIL\nFAIL\texample.com/x/ping\t0.014s\n"

    it "counts no go package that stopped for want of Docker among the failed tests, and gives no counts when the log has no other" $ do
      counted (passing <> noDocker "admin" <> noDocker "ledger") `shouldBe` Just TestCounts{testsPassed = 1, testsFailed = 0, testsSkipped = 0, testsPrintedSkip = 0}
      counted (failing <> noDocker "admin") `shouldBe` Just TestCounts{testsPassed = 0, testsFailed = 1, testsSkipped = 0, testsPrintedSkip = 0}
      counted (noDocker "admin") `shouldBe` Nothing

    it "counts a go package that stopped for a reason of its own as one failed test" $
      counted (passing <> "panic: open testdata/ledger.json: no such file or directory\nFAIL\texample.com/x/admin\t0.039s\n")
        `shouldBe` Just TestCounts{testsPassed = 1, testsFailed = 1, testsSkipped = 0, testsPrintedSkip = 0}

  describe "a container docker did not start" $ do
    let refusal = "Unable to find image 'sha256:0123' locally\ndocker: Error response from daemon: pull access denied for sha256, repository does not exist.\nSee 'docker run --help'.\n"

    it "is not run, and quotes docker's error, when docker exited 125 and it has no start time" $ do
      notStarted (Just 125) Nothing refusal
        `shouldBe` Just "docker could not start its container: docker: Error response from daemon: pull access denied for sha256, repository does not exist."

    it "quotes docker's error, not the hint to its help that follows, when the error holds no word such as error or failed" $
      forM_ ["See 'docker run --help'.", "Run 'docker run --help' for more information"] $ \hint ->
        notStarted (Just 125) Nothing ("docker: Cannot connect to the Docker daemon at unix:///var/run/docker.sock. Is the docker daemon running?\n\n" <> hint <> "\n")
          `shouldBe` Just "docker could not start its container: docker: Cannot connect to the Docker daemon at unix:///var/run/docker.sock. Is the docker daemon running?"

    it "quotes a long error of docker's to its end, which names the cause" $ do
      let failed = "docker: Error response from daemon: failed to create task for container: failed to create shim task: OCI runtime create failed: runc create failed: unable to start container process: error during container init: exec: \"sh\": executable file not found in $PATH: unknown"
      notStarted (Just 127) (Just "0001-01-01T00:00:00Z") (failed <> "\n\nRun 'docker run --help' for more information\n")
        `shouldBe` Just ("docker could not start its container: " <> failed)
      notStarted (Just 127) (Just "0001-01-01T00:00:00Z") ("error: " <> T.replicate 300 "x" <> ": the cause")
        `shouldBe` Just ("docker could not start its container: " <> T.replicate 289 "x" <> ": the cause")

    it "is not run when docker exited 125, 126 or 127 and its start time is the year 1" $
      forM_ [125, 126, 127] $ \exit ->
        notStarted (Just exit) (Just "0001-01-01T00:00:00Z") refusal `shouldSatisfy` isJust

    it "ran when it has a start time, though its own command exited 125, 126 or 127" $
      forM_ [125, 126, 127] $ \exit ->
        notStarted (Just exit) (Just "2026-12-12T17:13:15.512Z") "sh: exit" `shouldBe` Nothing

    it "gives no reason when docker exited 124 at the time limit or could not be run, though its start time is the year 1" $
      forM_ [Just 124, Nothing] $ \exit ->
        notStarted exit (Just "0001-01-01T00:00:00Z") refusal `shouldBe` Nothing

    it "ran when docker exited with another code than 125 and gave no start time" $
      forM_ [1, 126, 127] $ \exit ->
        notStarted (Just exit) Nothing "sh: exit" `shouldBe` Nothing

-- | How the reason starts of a fetch whose log shows no failed download.
fetchUnclean :: Text
fetchUnclean = "the step that fetches the dependencies did not end cleanly: "

-- | Two findings of Maven's checkstyle plugin, which name a place in the
-- two forms that a Java compiler does too.
checkstyleFindings :: [Text]
checkstyleFindings =
  [ "[ERROR] src/main/java/App.java:[12,5] (javadoc) MissingJavadocMethod: Missing a Javadoc comment."
  , "[ERROR] /w/src/src/main/java/App.java:4:23: Name 'Twice' must match pattern '^[a-z][a-zA-Z0-9]*$'. [MethodName]"
  ]

-- | The error that Maven ends with after findings of that plugin.
checkstyleViolation :: Text
checkstyleViolation = "[ERROR] Failed to execute goal org.apache.maven.plugins:maven-checkstyle-plugin:3.6.0:check (validate) on project app: You have 1 Checkstyle violation."

-- | The line in which Maven's enforcer refuses the JDK of a run, for the range
-- of versions that a project allows.
refusedJdk :: Text -> Text
refusedJdk range =
  "[ERROR] Detected JDK /nix/store/gg0wn4a2sg7l0s2jd9jh8haqrgn4avnh-openjdk-headless-17.0.20.1+1/lib/openjdk is version 17.0.20-1 which is not in the allowed range " <> range <> "."

-- | What @go test@ prints of a package that stopped when it found no Docker.
noDocker :: Text -> Text
noDocker package =
  "{\"level\":\"fatal\",\"error\":\"dial unix /var/run/docker.sock: connect: no such file or directory\",\"message\":\"Could not ping docker\"}\nFAIL\texample.com/x/"
    <> package
    <> "\t0.039s\n"

-- | What a Java client says when nothing answers at the port of a node.
nodeRefused :: Text
nodeRefused = "io.grpc.netty.shaded.io.netty.channel.AbstractChannel$AnnotatedConnectException: finishConnect(..) failed: Connection refused: /127.0.0.1:3975"

-- | A phase that ended by itself with this exit and this log, within its
-- time and its memory, that asked for no host the proxy refused, and after
-- which the disk was not read.
phase :: Int -> Text -> PhaseOutcome
phase code logText = PhaseOutcome{phaseExit = Just code, phaseTimedOut = False, phaseOomKilled = False, phaseDiskUsed = Nothing, phaseLog = logText, phaseRefused = []}
