-- | Which of a log's lines are read for each failed test, and its name.
module Dfreview.Sandbox.Output.ReportsSpec (spec) where

import Dfreview.Sandbox.Output.Reports (Report (..), failedReports)
import Dfreview.Sandbox.Output.Reports.Common (ofOne)
import Test.Hspec

spec :: Spec
spec =
  describe "failedReports" $ do
    it "names each failed test as its runner prints it, and a vitest file that failed outside its tests by its path alone" $ do
      let names ls = map reportName (failedReports ls)
      names ["failures:", "---- tests::counts stdout ----", "thread 'tests::counts' panicked at src/lib.rs:16:53:"]
        `shouldBe` [Just "tests::counts"]
      names ["--- FAIL: TestLedger (0.01s)", "    --- FAIL: TestLedger/submits (0.00s)", "    ledger_test.go:31: got 2 parties, want 3", "FAIL\texample.com/x/ledger\t0.014s"]
        `shouldBe` [Just "TestLedger", Just "TestLedger/submits"]
      names [" FAIL  test/ledger.test.js > ledger > counts [ 1, 2 ]", "AssertionError: 2 == 3"]
        `shouldBe` [Just "test/ledger.test.js > ledger > counts [ 1, 2 ]"]
      names [" FAIL  test/codec.test.ts [ test/codec.test.ts ]", "ReferenceError: amount is not defined"]
        `shouldBe` [Just "test/codec.test.ts"]
      names ["  ● ledger › counts", "    expect(received).toBe(expected)"] `shouldBe` [Just "ledger › counts"]
      names ["=== FAILURES ===", "___ test_counts ___", "E       assert 2 == 3"] `shouldBe` [Just "test_counts"]
      names ["Main:counts FAILURE (com.acme.ScriptError: Failure, expected 2 == 3)"] `shouldBe` [Just "Main:counts"]

    it "reads a go package's lines since those of the package before it, which passed from the cache, has no tests, failed or did not build, and not the package's own path" $ do
      let noDocker = "Cannot connect to the Docker daemon at unix:///var/run/docker.sock"
          stopped = "panic: open testdata/ledger.json: no such file or directory"
          rejected = "codec/codec_test.go:9:2: undefined: missing"
          ledgerAfter package = failedReports [noDocker, package, stopped, "FAIL\texample.com/x/ledger\t0.039s"]
          unnamed line = Report{reportTests = 1, reportName = Nothing, reportLines = [line]}
      ledgerAfter "ok  \texample.com/x/codec\t(cached)" `shouldBe` [unnamed stopped]
      ledgerAfter "?   \texample.com/x/codec\t[no test files]" `shouldBe` [unnamed stopped]
      ledgerAfter "FAIL\texample.com/x/codec\t0.012s" `shouldBe` [unnamed noDocker, unnamed stopped]
      failedReports [stopped, "FAIL\texample.com/x/participant/unavailable\t0.039s"] `shouldBe` [unnamed stopped]
      failedReports [rejected, "FAIL\texample.com/x/codec [build failed]", noDocker, "FAIL\texample.com/x/ledger\t0.039s"]
        `shouldBe` [unnamed rejected, unnamed noDocker]

    it "reads the lines of go test -v's parallel tests where each goes on, and none of a test that never started in the log" $ do
      let again = "    ledger_test.go:18: dial tcp 127.0.0.1:3975: connect: connection refused, trying again"
          refused = "    ledger_test.go:20: dial tcp 127.0.0.1:3975: connect: connection refused"
          interleaved result =
            failedReports
              [ "=== RUN   TestSubmit"
              , "=== PAUSE TestSubmit"
              , "=== RUN   TestParse"
              , "=== PAUSE TestParse"
              , "=== CONT  TestSubmit"
              , again
              , "=== CONT  TestParse"
              , "    parse_test.go:12: parsed 3 amounts"
              , "=== CONT  TestSubmit"
              , refused
              , "--- PASS: TestParse (0.00s)"
              , "--- " <> result <> ": TestSub (0.00s)"
              , "--- FAIL: TestSubmit (0.00s)"
              , "FAIL\texample.com/sdk/ledger\t0.014s"
              ]
      interleaved "PASS" `shouldBe` [ofOne "TestSubmit" [again, refused]]
      interleaved "FAIL" `shouldBe` [ofOne "TestSub" [], ofOne "TestSubmit" [again, refused]]

    it "reads each entry of mocha's list of the failures, named by its titles, and not the tree before the list or what is printed after it" $
      failedReports
        [ "  1) opens the wallet"
        , ""
        , ""
        , "  0 passing (20ms)"
        , "  2 failing"
        , ""
        , "  1) opens the wallet:"
        , "     Error: connect ECONNREFUSED 127.0.0.1:3975"
        , ""
        , "  2) ledger"
        , "       says that the participant is unreachable:"
        , ""
        , "      AssertionError [ERR_ASSERTION]: 2 == 3"
        , ""
        , ""
        , ""
        , "CANTON_TOKEN is not set; the live test returns early"
        ]
        `shouldBe` [ ofOne "opens the wallet" ["     Error: connect ECONNREFUSED 127.0.0.1:3975", ""]
                   , ofOne "ledger says that the participant is unreachable" ["", "      AssertionError [ERR_ASSERTION]: 2 == 3"]
                   ]
