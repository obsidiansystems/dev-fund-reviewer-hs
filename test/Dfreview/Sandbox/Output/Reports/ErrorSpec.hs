-- | Which of a failed test's lines give its error, in the forms in which the
-- runners print one.
module Dfreview.Sandbox.Output.Reports.ErrorSpec (spec) where

import Dfreview.Sandbox.Output.Reports.Error (reportError)
import Test.Hspec

spec :: Spec
spec = describe "reportError" $ do
  let gives printed failure = reportError printed `shouldBe` Just failure

  it "gives the first line that says what went wrong, with the two values that an assertion compared" $ do
    ["    ledger_test.go:36: got 2, want 3", "    ledger_test.go:41: got 0, want 1"] `gives` "ledger_test.go:36: got 2, want 3"
    ["assertion `left == right` failed", "  left: 2", " right: 3", "note: run with `RUST_BACKTRACE=1`"] `gives` "assertion `left == right` failed left: 2 right: 3"
    ["", "    expect(received).toBe(expected) // Object.is equality", "", "    Expected: 3", "    Received: 2", "", "    >  9 |   expect(1 + 1).toBe(3)"]
      `gives` "expect(received).toBe(expected) // Object.is equality Expected: 3 Received: 2"
    ["    assert.equal(received, expected)", "", "    Expected value to be equal to:", "      3"] `gives` "assert.equal(received, expected)"
    ["  error: '2 == 3'", "  code: 'ERR_ASSERTION'"] `gives` "'2 == 3'"
    ["org.opentest4j.AssertionFailedError: [open offers] ", "expected: 3", " but was: 2", "\tat com.acme.LedgerTest.offers(LedgerTest.java:23)"]
      `gives` "org.opentest4j.AssertionFailedError: [open offers] expected: 3 but was: 2"

  it "follows a heading, or the first line of a Go test's message, with the lines that it stands over, up to a place or to a line further out" $ do
    ["  AssertionError [ERR_ASSERTION]: Expected values to be strictly equal:", "  ", "  7 !== 8", "  ", "      at TestContext.<anonymous> (file:///w/repo/test/ledger.test.js:9:52) {", "    code: 'ERR_ASSERTION'"]
      `gives` "AssertionError [ERR_ASSERTION]: Expected values to be strictly equal: 7 !== 8"
    ["  error: |-", "    Expected values to be strictly equal:", "    ", "    7 !== 8", "    ", "  code: 'ERR_ASSERTION'"] `gives` "Expected values to be strictly equal: 7 !== 8"
    ["    ledger_test.go:36: ", "        no offer"] `gives` "ledger_test.go:36: no offer"
    ["    forcestop_test.go:26: ForceStop: exit status 1", "        coreutils: unknown program 'docker'", "    forcestop_test.go:31: want 1 call"]
      `gives` "forcestop_test.go:26: ForceStop: exit status 1 coreutils: unknown program 'docker'"
    ["    ledger_test.go:36: unexpected offers:", "        + offer 3", "    ledger_test.go:41: want 1 call"] `gives` "ledger_test.go:36: unexpected offers: + offer 3"

  it "starts at the error that pytest, testify or a Rust panic marks, else at the one that a Rust test returned, and not at what the test printed" $ do
    ["read 2 offers", "Error: invalid amount", "", "thread 'tests::counts' (6) panicked at src/lib.rs:16:53:", "no offer"] `gives` "no offer"
    ["thread 'tests::counts' panicked at 'no offer', src/lib.rs:16:53"] `gives` "'no offer', src/lib.rs:16:53"
    ["E       assert (1 + 1) == 3", "--- Captured stderr call ---", "Error: no offer"] `gives` "assert (1 + 1) == 3"
    ["    db_test.go:22: ", "        \tError Trace:\t/w/src/db_test.go:22", "        \tError:      \tReceived unexpected error:", "        \t            \tfailpoint does not exist", "        \tTest:       \tTestMapFail"]
      `gives` "failpoint does not exist"
    ["    ledger_test.go:36: ", "        \tError Trace:\t/w/src/ledger_test.go:36", "        \tError:      \tNot equal: ", "        \t            \texpected: 3", "        \t            \tactual  : 2", "        \tTest:       \tTestCounts"]
      `gives` "expected: 3 actual : 2"
    ["read 2 offers", "Error: \"no offer\""] `gives` "Error: \"no offer\""

  it "starts at the message that a Go test gives in its own file, else at a helper's, and not at what the program printed" $ do
    ["2026/12/27 18:31:03 create instance \"cancelme\": exit_code=2", "    cancel_test.go:123: DELETE status = 404, want 204"]
      `gives` "cancel_test.go:123: DELETE status = 404, want 204"
    ["    logger.go:146: INFO read 2 offers", "    ledger_test.go:36: got 2, want 3"] `gives` "ledger_test.go:36: got 2, want 3"
    ["Error: unknown command", "    up_test.go:33: exit code 1, want 0"] `gives` "up_test.go:33: exit code 1, want 0"
    ["read 2 offers", "Error: unknown command", "    helpers.go:44: no offer"] `gives` "helpers.go:44: no offer"

  it "leaves out the kind and the code that Daml puts before the message of an exception" $
    ["Error: User failure: UNHANDLED_EXCEPTION/DA.Exception.GeneralError:GeneralError (error category 9): expected no offer"] `gives` "expected no offer"

  it "leaves out the calls that a Python exception group prints before its error" $
    ["  + Exception Group Traceback (most recent call last):", "  |   File \"/w/repo/test_ledger.py\", line 9, in test_offers", "  |     async with TaskGroup() as group:", "  | ExceptionGroup: unhandled errors in a TaskGroup (1 sub-exception)", "  +-+---------------- 1 ----------------"]
      `gives` "ExceptionGroup: unhandled errors in a TaskGroup (1 sub-exception)"

  it "gives none for a report that shows only where the test failed" $
    reportError ["", "  at Context.counts (test/ledger.spec.js:4:77)"] `shouldBe` Nothing
