-- | What is read of each Daml script that failed.
module Dfreview.Sandbox.Output.Reports.DamlScriptSpec (spec) where

import Dfreview.Sandbox.Output.Reports.Common (ofOne)
import Dfreview.Sandbox.Output.Reports.DamlScript (scriptReports)
import Test.Hspec

spec :: Spec
spec =
  describe "scriptReports" $ do
    it "reads the error on each failed script's line, without its class and its brackets, and not the lines under it" $
      scriptReports
        [ "Main:refuses FAILURE (com.digitalasset.daml.lf.engine.script.Script$FailedCmd: Command Submit failed: Template precondition violated: Note {text = \"\"}"
        , "    in create command 115254d1:Main:Note."
        , ""
        , "Daml stacktrace:"
        , "submit at 115254d1af5020da:Main:24)"
        , "Main:pays SUCCESS"
        , "Ledger.Main:counts' FAILURE (com.digitalasset.daml.lf.engine.free.InterpretationError: Error: User failure: Failure, expected 1 == 2)"
        ]
        `shouldBe` [ ofOne "Main:refuses" ["Command Submit failed: Template precondition violated: Note {text = \"\"}"]
                   , ofOne "Ledger.Main:counts'" ["Error: User failure: Failure, expected 1 == 2"]
                   ]

    it "takes the class for the error of a script that failed with no message" $
      scriptReports ["Main:stops FAILURE (java.lang.StackOverflowError)"] `shouldBe` [ofOne "Main:stops" ["java.lang.StackOverflowError"]]

    it "names each script that failed under dpm test, whose line gives no error" $
      scriptReports ["daml/Main.daml:pays: ok, 1 active contracts, 1 transactions.", "daml/Main.daml:swaps: failed", "daml/Main.daml:stops: FAILED"]
        `shouldBe` [ofOne "daml/Main.daml:swaps" ["failed"], ofOne "daml/Main.daml:stops" ["FAILED"]]
