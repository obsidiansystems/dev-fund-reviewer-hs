-- | The log of a run, as a claim on its lines and the model's tool read it.
module Dfreview.Verify.Claims.RunsSpec (spec) where

import Dfreview.Agent.Canned (noSources)
import Dfreview.Host.QueueSpec (logFile, run)
import Dfreview.Types.Sandbox (LogFile (..))
import Dfreview.Verify.Claims.Runs (runLog)
import Dfreview.Verify.Sources (Sources (..))
import Test.Hspec

spec :: Spec
spec =
  describe "runLog" $
    it "gives the log that a run's record names, and says when the record names none or when the log is not there" $ do
      let sources = noSources{sourceLog = \name -> pure (lookup name [("run-1.log", "test one\ntest two")])}
      mapM (runLog sources) [run (Just logFile), run Nothing, run (Just logFile{logName = "run-2.log"})]
        `shouldReturn` [ Right "test one\ntest two"
                       , Left "run run-1 has no log"
                       , Left "the log of run run-1 is not there with the digest the test host signed"
                       ]
