-- | Which lines of a JVM test runner's output are read for each failed test.
module Dfreview.Sandbox.Output.Reports.JvmSpec (spec) where

import Dfreview.Sandbox.Output.Reports.Common (ofOne)
import Dfreview.Sandbox.Output.Reports.Jvm (gradleReports, scalaTestReports, surefireReports)
import Test.Hspec

spec :: Spec
spec = do
  describe "surefireReports" $ do
    it "reads the lines under each failed test's line up to a blank one, and not the class's own line or the results that name the test again" $
      surefireReports
        [ "[ERROR] Tests run: 3, Failures: 1, Errors: 1, Skipped: 0, Time elapsed: 0.077 s <<< FAILURE! -- in com.acme.LedgerTest"
        , "[ERROR] com.acme.LedgerTest.submitsACommand -- Time elapsed: 0.035 s <<< ERROR!"
        , "io.grpc.StatusRuntimeException: UNAVAILABLE: io exception"
        , "Caused by: java.net.ConnectException: finishConnect(..) failed: Connection refused"
        , ""
        , "[ERROR] com.acme.LedgerTest.counts -- Time elapsed: 0.008 s <<< FAILURE!"
        , "org.opentest4j.AssertionFailedError: expected: <3> but was: <2>"
        , ""
        , "[INFO] Results:"
        , "[ERROR] Failures: "
        , "[ERROR]   LedgerTest.counts:19 expected: <3> but was: <2>"
        ]
        `shouldBe` [ ofOne "com.acme.LedgerTest.submitsACommand" ["io.grpc.StatusRuntimeException: UNAVAILABLE: io exception", "Caused by: java.net.ConnectException: finishConnect(..) failed: Connection refused"]
                   , ofOne "com.acme.LedgerTest.counts" ["org.opentest4j.AssertionFailedError: expected: <3> but was: <2>"]
                   ]

    it "names a test whose time follows its name with no hyphens, as surefire 2 prints it" $
      surefireReports ["[ERROR] counts(com.acme.LedgerTest)  Time elapsed: 0.005 s  <<< FAILURE!", "java.lang.AssertionError: expected:<3> but was:<2>"]
        `shouldBe` [ofOne "counts(com.acme.LedgerTest)" ["java.lang.AssertionError: expected:<3> but was:<2>"]]

  describe "gradleReports" $
    it "reads the lines indented under each failed test's line, and not what another test printed" $
      gradleReports
        [ "LedgerTest > submitsACommand() FAILED"
        , "    io.grpc.StatusRuntimeException: UNAVAILABLE: io exception"
        , ""
        , "        Caused by:"
        , "        java.net.ConnectException: finishConnect(..) failed: Connection refused"
        , ""
        , "LiveTest > submits() STANDARD_OUT"
        , "    CANTON_TOKEN is not set; the live test returns early"
        , ""
        , "LedgerTest > counts() FAILED"
        , "    org.opentest4j.AssertionFailedError: expected: <3> but was: <2>"
        , ""
        , "4 tests completed, 2 failed"
        ]
        `shouldBe` [ ofOne "LedgerTest > submitsACommand()" ["    io.grpc.StatusRuntimeException: UNAVAILABLE: io exception", "", "        Caused by:", "        java.net.ConnectException: finishConnect(..) failed: Connection refused", ""]
                   , ofOne "LedgerTest > counts()" ["    org.opentest4j.AssertionFailedError: expected: <3> but was: <2>", ""]
                   ]

  describe "scalaTestReports" $
    it "reads the first line and the causes of each failed test and of a suite that stopped, and not what a test printed, the next scope's name or a canceled test's cause" $
      scalaTestReports
        [ "[info] - should say that the participant is unreachable *** FAILED ***"
        , "CANTON_TOKEN is not set; the live test returns early"
        , "[info]   org.scalatest.exceptions.TestFailedException was thrown. (LedgerSpec.scala:22)"
        , "[info]   when the participant is unavailable"
        , "[info]   - should answer from the cache !!! CANCELED !!!"
        , "[info]     no node to stop (LedgerSpec.scala:30)"
        , "[info]     Cause: java.net.ConnectException: finishConnect(..) failed: Connection refused"
        , "[info] com.acme.WalletSpec *** ABORTED ***"
        , "[info]   java.lang.IllegalStateException: could not open the wallet"
        , "[info]   ..."
        , "[info]   Cause: io.grpc.StatusRuntimeException: UNAVAILABLE: io exception"
        , "[info]   ..."
        , "[info]   Cause: java.net.ConnectException: finishConnect(..) failed: Connection refused"
        , "[info] *** 1 SUITE ABORTED ***"
        ]
        `shouldBe` [ ofOne "should say that the participant is unreachable" ["  org.scalatest.exceptions.TestFailedException was thrown. (LedgerSpec.scala:22)"]
                   , ofOne "com.acme.WalletSpec" ["  java.lang.IllegalStateException: could not open the wallet", "  Cause: io.grpc.StatusRuntimeException: UNAVAILABLE: io exception", "  Cause: java.net.ConnectException: finishConnect(..) failed: Connection refused"]
                   ]
