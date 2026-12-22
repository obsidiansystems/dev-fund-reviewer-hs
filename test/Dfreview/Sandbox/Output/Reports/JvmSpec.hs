-- | Which lines of a JVM test runner's output are read for each failed test.
module Dfreview.Sandbox.Output.Reports.JvmSpec (spec) where

import Dfreview.Sandbox.Output.Reports.Common (ofOne)
import Dfreview.Sandbox.Output.Reports.Jvm (gradleReports, surefireReports)
import Test.Hspec

spec :: Spec
spec = do
  describe "surefireReports" $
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
        `shouldBe` [ ofOne ["io.grpc.StatusRuntimeException: UNAVAILABLE: io exception", "Caused by: java.net.ConnectException: finishConnect(..) failed: Connection refused"]
                   , ofOne ["org.opentest4j.AssertionFailedError: expected: <3> but was: <2>"]
                   ]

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
        `shouldBe` [ ofOne ["    io.grpc.StatusRuntimeException: UNAVAILABLE: io exception", "", "        Caused by:", "        java.net.ConnectException: finishConnect(..) failed: Connection refused", ""]
                   , ofOne ["    org.opentest4j.AssertionFailedError: expected: <3> but was: <2>", ""]
                   ]
