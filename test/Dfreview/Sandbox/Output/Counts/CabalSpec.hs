-- | The tests counted of the suites that Cabal runs, by the lines that the
-- runners print.
module Dfreview.Sandbox.Output.Counts.CabalSpec (spec) where

import Dfreview.Sandbox.Output.Counts.Cabal (cabalCounts, cabalLine, cabalStart)
import Dfreview.Types.Check (TestCounts (..))
import Test.Hspec

spec :: Spec
spec = do
  describe "cabalStart" $
    it "has counted no test" $
      cabalCounts cabalStart `shouldBe` Nothing

  describe "cabalLine" $ do
    let suite result printed = "Test suite spec: RUNNING..." : printed <> ["Test suite spec: " <> result]
        gives ls (passed, failed, skipped) =
          cabalCounts (foldl' cabalLine cabalStart ls)
            `shouldBe` Just TestCounts{testsPassed = passed, testsFailed = failed, testsSkipped = skipped, testsPrintedSkip = 0}

    it "counts the tests in the summary of hspec, tasty, HUnit or hedgehog" $ do
      suite "FAIL" ["  doubles two [✘]", "", "Finished in 0.0702 seconds", "4 examples, 1 failure, 1 pending"] `gives` (2, 1, 1)
      suite "PASS" ["1 example, 0 failures"] `gives` (1, 0, 0)
      suite "PASS" ["All 2 tests passed (0.00s)"] `gives` (2, 0, 0)
      suite "FAIL" ["1 out of 2 tests failed (0.00s)"] `gives` (1, 1, 0)
      suite "FAIL" ["Cases: 4  Tried: 0  Errors: 0  Failures: 0", "Cases: 4  Tried: 3  Errors: 1  Failures: 0", "Cases: 4  Tried: 4  Errors: 1  Failures: 1"] `gives` (2, 2, 0)
      suite "FAIL" ["  ✓ prop_even passed 100 tests.", "  ✗ 1 failed, 1 succeeded."] `gives` (1, 1, 0)
      suite "PASS" ["  ✓ 2 succeeded."] `gives` (2, 0, 0)
      suite "FAIL" ["  ✗ 2 failed."] `gives` (0, 2, 0)
      suite "FAIL" ["  ✗ 1 failed, 1 gave up, 2 succeeded.", "  ⚐ 1 gave up."] `gives` (2, 3, 0)

    it "counts no test as passed when a summary names more failed tests than tests" $
      suite "FAIL" ["1 example, 2 failures"] `gives` (0, 2, 0)

    it "counts a suite without a summary as one test, and one that failed with no failed test in its summary as one failed test more" $ do
      suite "PASS" ["fine"] `gives` (1, 0, 0)
      suite "FAIL" ["spec: no settings file"] `gives` (0, 1, 0)
      suite "ERROR" [] `gives` (0, 1, 0)
      suite "FAIL" ["2 examples, 0 failures"] `gives` (2, 1, 0)

    it "adds up the suites, and the summaries that one suite prints" $
      (suite "FAIL" ["1 out of 2 tests failed (0.00s)"] <> suite "PASS" ["  ✓ 2 succeeded.", "  ✓ 3 succeeded."]) `gives` (6, 1, 0)

    it "reads the result of a suite that ended its output with no line end" $
      ["Test suite spec: RUNNING...", "fineTest suite spec: PASS"] `gives` (1, 0, 0)

    it "reads no summary outside a suite, and counts none that has not ended" $ do
      (suite "PASS" ["1 example, 0 failures"] <> ["12 examples, 0 failures"]) `gives` (1, 0, 0)
      cabalCounts (foldl' cabalLine cabalStart ["12 examples, 0 failures", "Test suite spec: RUNNING...", "3 examples, 0 failures"]) `shouldBe` Nothing
