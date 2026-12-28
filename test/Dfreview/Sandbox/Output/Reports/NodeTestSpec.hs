-- | Which lines of @node --test@'s output are read for each failure, in its
-- TAP output and in its spec reporter's.
module Dfreview.Sandbox.Output.Reports.NodeTestSpec (spec) where

import Dfreview.Sandbox.Output.Reports.Common (Report (..), ofOne)
import Dfreview.Sandbox.Output.Reports.NodeTest (nodeReports)
import Test.Hspec

spec :: Spec
spec =
  describe "nodeReports" $ do
    it "reads each failed test's error in TAP output up to its stack, and none of a test that is still to do or was skipped" $
      nodeReports
        [ "not ok 1 - submits a command"
        , "  ---"
        , "  location: '/w/repo/test/participant-unavailable.test.js:7:3'"
        , "  failureType: 'testCodeFailure'"
        , "  error: 'connect ECONNREFUSED 127.0.0.1:3975'"
        , "  code: 'ECONNREFUSED'"
        , "  stack: |-"
        , "    TCPConnectWrap.afterConnect [as oncomplete] (node:net:1638:16)"
        , "  ..."
        , "not ok 2 - rounds a fee # TODO waits for the fee table"
        , "  ---"
        , "  error: 'not written yet'"
        , "  ..."
        , "not ok 3 - closes the wallet # SKIP has no wallet"
        , "  ---"
        , "  error: 'no wallet to close'"
        , "  ..."
        , "not ok 4 - rejects an offer # EXPECTED FAILURE"
        , "  ---"
        , "  error: 'The input did not match the regular expression /not enough/'"
        , "  ..."
        , "CANTON_TOKEN is not set; the live test returns early"
        ]
        `shouldBe` [ ofOne "submits a command" ["  error: 'connect ECONNREFUSED 127.0.0.1:3975'", "  code: 'ECONNREFUSED'"]
                   , ofOne "rejects an offer" ["  error: 'The input did not match the regular expression /not enough/'"]
                   ]

    it "reports a suite that failed only through its tests with the last of them, and a test that its suite cancelled with the suite's own error" $
      nodeReports
        [ "    not ok 1 - submits a command"
        , "      ---"
        , "      error: 'connect ECONNREFUSED 127.0.0.1:3975'"
        , "      ..."
        , "not ok 1 - ledger"
        , "  ---"
        , "  failureType: 'subtestsFailed'"
        , "  error: '1 subtest failed'"
        , "  ..."
        , "    not ok 1 - opens"
        , "      ---"
        , "      error: 'test did not finish before its parent and was cancelled'"
        , "      ..."
        , "not ok 2 - wallet"
        , "  ---"
        , "  failureType: 'hookFailed'"
        , "  error: 'connect ECONNREFUSED 127.0.0.1:3901'"
        , "  ..."
        , "not ok 3 - rounds a fee"
        , "  ---"
        , "  error: '2 == 3'"
        , "  ..."
        ]
        `shouldBe` [ Report{reportTests = 2, reportName = Just "submits a command", reportLines = ["      error: 'connect ECONNREFUSED 127.0.0.1:3975'"]}
                   , Report{reportTests = 2, reportName = Just "wallet", reportLines = ["  error: 'connect ECONNREFUSED 127.0.0.1:3901'"]}
                   , ofOne "rounds a fee" ["  error: '2 == 3'"]
                   ]

    it "reads the error of each failure in the spec reporter's tree from the list after it, and no line of another tool or of a test that is still to do" $
      nodeReports
        [ "✖ 2 problems (0 errors, 2 warnings)"
        , "▶ ledger"
        , "  ▶ submits"
        , "    ✖ through the client (6.982147ms)"
        , "  ✖ submits (7.1ms)"
        , "✖ ledger (30.994406ms)"
        , "✖ rounds a fee (0.2ms) # waits for the fee table"
        , "✖ rejects an offer after (5ms) (2.1ms) # EXPECTED FAILURE"
        , ""
        , "✖ failing tests:"
        , ""
        , "test at test/ledger.test.js:8:3"
        , "✖ through the client (6.982147ms)"
        , "  Error: could not submit the command"
        , "    [cause]: Error: connect ECONNREFUSED 127.0.0.1:3975"
        , ""
        , "test at test/amount.test.js:7:1"
        , "✖ rounds a fee (0.2ms) # waits for the fee table"
        , "  Error: not written yet"
        , ""
        , "test at test/offer.test.js:3:1"
        , "✖ rejects an offer after (5ms) (2.1ms) # EXPECTED FAILURE"
        , "  AssertionError [ERR_ASSERTION]: The input did not match the regular expression /not enough/"
        , ""
        , "CANTON_TOKEN is not set; the live test returns early"
        ]
        `shouldBe` [ Report{reportTests = 3, reportName = Just "through the client", reportLines = ["  Error: could not submit the command", "    [cause]: Error: connect ECONNREFUSED 127.0.0.1:3975"]}
                   , ofOne "rejects an offer after (5ms)" ["  AssertionError [ERR_ASSERTION]: The input did not match the regular expression /not enough/"]
                   ]

    it "gives a test that ended before its subtest did an empty report, though another of its subtests failed with an error" $
      nodeReports
        [ "▶ ledger"
        , "  ✖ closes"
        , "  ✖ submits a command (18.801083ms)"
        , "✖ ledger (30.994406ms)"
        , ""
        , "✖ failing tests:"
        , ""
        , "✖ closes"
        , "  'test did not finish before its parent and was cancelled'"
        , ""
        , "✖ submits a command (18.801083ms)"
        , "  Error: connect ECONNREFUSED 127.0.0.1:3975"
        ]
        `shouldBe` [ofOne "submits a command" ["  Error: connect ECONNREFUSED 127.0.0.1:3975"], Report{reportTests = 2, reportName = Just "ledger", reportLines = []}]

    it "reads each run in a log with its own list of errors, as those of two packages" $ do
      let oneRun test failure = [test, "", "✖ failing tests:", "", test, failure, ""]
      nodeReports (oneRun "✖ opens (1.21932ms)" "  Error: could not open" <> oneRun "✖ closes (1.21932ms)" "  Error: could not close")
        `shouldBe` [ofOne "opens" ["  Error: could not open"], ofOne "closes" ["  Error: could not close"]]
