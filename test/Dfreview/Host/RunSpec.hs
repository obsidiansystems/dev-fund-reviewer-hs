-- | "Dfreview.Host.Run": the logs the host keeps of a plan's run.
module Dfreview.Host.RunSpec (spec) where

import Data.Text qualified as T
import Dfreview.Host.QueueSpec (logFile, result, run)
import Dfreview.Host.Run (keepLogs)
import Dfreview.Sandbox.Signing (signResult)
import Dfreview.Types.Sandbox (LogFile (logName), SandboxResult (resultRuns))
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec =
  describe "keepLogs" $
    it "keeps the second log when the first cannot be copied" $
      withSystemTempDirectory "dfreview-run" $ \folder -> do
        let names = ["run-1.log", "run-2.log"]
        -- a folder stands where the first log would be copied to
        mapM_ (createDirectoryIfMissing True . (folder </>)) ["run/logs", "logs/run-1.log"]
        mapM_ (\name -> writeFile (folder </> "run/logs" </> T.unpack name) "the log") names
        keepLogs folder (signResult Nothing result{resultRuns = [run (Just logFile{logName = name}) | name <- names]})
        readFile (folder </> "logs/run-2.log") `shouldReturn` "the log"
