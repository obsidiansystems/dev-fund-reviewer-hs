-- | Which of a log's lines are read for each failed test.
module Dfreview.Sandbox.Output.ReportsSpec (spec) where

import Data.Text (Text)
import Dfreview.Sandbox.Output.Reports (Report (..), failedReports)
import Test.Hspec

-- | The report of one failed test.
reportOf :: [Text] -> Report
reportOf ls = Report{reportTests = 1, reportLines = ls}

spec :: Spec
spec =
  describe "failedReports" $ do
    it "reads a go package's lines since those of the package before it, which passed from the cache, has no tests, failed or did not build, and not the package's own path" $ do
      let noDocker = "Cannot connect to the Docker daemon at unix:///var/run/docker.sock"
          stopped = "panic: open testdata/ledger.json: no such file or directory"
          rejected = "codec/codec_test.go:9:2: undefined: missing"
          ledgerAfter package = failedReports [noDocker, package, stopped, "FAIL\texample.com/x/ledger\t0.039s"]
      ledgerAfter "ok  \texample.com/x/codec\t(cached)" `shouldBe` [reportOf [stopped]]
      ledgerAfter "?   \texample.com/x/codec\t[no test files]" `shouldBe` [reportOf [stopped]]
      ledgerAfter "FAIL\texample.com/x/codec\t0.012s" `shouldBe` [reportOf [noDocker], reportOf [stopped]]
      failedReports [stopped, "FAIL\texample.com/x/participant/unavailable\t0.039s"] `shouldBe` [reportOf [stopped]]
      failedReports [rejected, "FAIL\texample.com/x/codec [build failed]", noDocker, "FAIL\texample.com/x/ledger\t0.039s"]
        `shouldBe` [reportOf [rejected], reportOf [noDocker]]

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
      interleaved "PASS" `shouldBe` [reportOf [again, refused]]
      interleaved "FAIL" `shouldBe` [reportOf [], reportOf [again, refused]]

    it "reads each entry of mocha's list of the failures without its titles, and not the tree before the list or what is printed after it" $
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
        `shouldBe` [ reportOf ["     Error: connect ECONNREFUSED 127.0.0.1:3975", ""]
                   , reportOf ["", "      AssertionError [ERR_ASSERTION]: 2 == 3"]
                   ]
