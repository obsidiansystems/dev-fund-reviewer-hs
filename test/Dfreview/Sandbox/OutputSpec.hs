-- | What the output readers make of real-looking logs: the runners'
-- counts, printed skips, and the statuses of a run's two phases.
module Dfreview.Sandbox.OutputSpec (spec) where

import qualified Data.Text as T
import Dfreview.Sandbox.Output
import Dfreview.Types.Check (Status (..), TestCounts (..))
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
      `shouldBe` Just TestCounts {testsPassed = 2, testsFailed = 0, testsSkipped = 1, testsPrintedSkip = 0}

  it "counts pytest's framed last line" $
    testCounts "tests/a.py .sF\n============ 1 failed, 10 passed, 1 skipped in 1.20s ============"
      `shouldBe` Just TestCounts {testsPassed = 10, testsFailed = 1, testsSkipped = 1, testsPrintedSkip = 0}

  it "counts go test -v's lines per test" $
    testCounts
      ( T.unlines
          [ "=== RUN TestOne"
          , "--- PASS: TestOne (0.00s)"
          , "=== RUN TestTwo"
          , "--- FAIL: TestTwo (0.00s)"
          ]
      )
      `shouldBe` Just TestCounts {testsPassed = 1, testsFailed = 1, testsSkipped = 0, testsPrintedSkip = 0}

  it "counts jest's summary" $
    testCounts "Tests: 1 failed, 2 skipped, 5 passed, 8 total"
      `shouldBe` Just TestCounts {testsPassed = 5, testsFailed = 1, testsSkipped = 2, testsPrintedSkip = 0}

  it "counts a passing test that printed it skipped its work" $
    testCounts
      ( T.unlines
          [ "test a::needs_a_node ... ok"
          , ""
          , "stdout ----"
          , "skipping: no node reachable"
          , ""
          , "test result: ok. 1 passed; 0 failed; 0 ignored"
          ]
      )
      `shouldBe` Just TestCounts {testsPassed = 1, testsFailed = 0, testsSkipped = 0, testsPrintedSkip = 1}

  it "gives no counts when no runner printed a summary" $
    testCounts "hello world" `shouldBe` Nothing

  it "quotes the last error line of a failed log" $ do
    failLine (T.unlines ["[dfreview] setup done", "npm ERR! Test failed. See above.", "exit 1"])
      `shouldSatisfy` (T.isInfixOf "Test failed")

  it "never reads a failed fetch as a finding" $ do
    let refused = PhaseOutcome {phaseExit = Just 0, phaseTimedOut = False, phaseLog = "", phaseRefused = ["registry.example.com"]}
    classify refused Nothing
      `shouldBe` ( Unverified
                 , "the fetch needed registry.example.com, which is not an approved package source"
                 )

  it "passes a run whose tests passed" $ do
    let fetch = PhaseOutcome {phaseExit = Just 0, phaseTimedOut = False, phaseLog = "ok", phaseRefused = []}
        test = PhaseOutcome {phaseExit = Just 0, phaseTimedOut = False, phaseLog = "test result: ok. 3 passed; 0 failed; 0 ignored", phaseRefused = []}
    classify fetch (Just test)
      `shouldBe` ( Pass
                 , "the project's own tests passed: 3 passed, 0 of them printed that they skipped their work"
                 )

  it "fails a run whose tests failed, quoting the failure" $ do
    let fetch = PhaseOutcome {phaseExit = Just 0, phaseTimedOut = False, phaseLog = "ok", phaseRefused = []}
        test =
          PhaseOutcome
            { phaseExit = Just 1
            , phaseTimedOut = False
            , phaseLog = "test result: FAILED. 2 passed; 1 failed; 0 ignored\nerrors: the delivery is wrong"
            , phaseRefused = []
            }
    classify fetch (Just test)
      `shouldBe` (Fail, "the project's own tests failed: errors: the delivery is wrong")

  it "cannot verify a run that reached its time limit" $ do
    let fetch = PhaseOutcome {phaseExit = Just 0, phaseTimedOut = False, phaseLog = "ok", phaseRefused = []}
        test = PhaseOutcome {phaseExit = Nothing, phaseTimedOut = True, phaseLog = "still running", phaseRefused = []}
    classify fetch (Just test) `shouldBe` (Unverified, "the run reached its time limit before it ended")
