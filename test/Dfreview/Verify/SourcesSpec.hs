-- | The logs of the test runs that a run folder keeps: those it holds with
-- the sha256 the host signed.
module Dfreview.Verify.SourcesSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Dfreview.Json (sha256Hex)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Sandbox (LogFile (..), Network (..), RunRecord (..))
import Dfreview.Verify.Sources (keptLogs)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

-- | The bytes a run wrote to its log.
logged :: ByteString
logged = "test one\ntest two\n"

-- | Run @ident@ and its log @ident.log@, which the test host signed with
-- this sha256.
run :: Text -> Text -> RunRecord
run ident digest =
  RunRecord
    { recordId = ident
    , recordRepo = "acme/widget"
    , recordSha = "a1b2c3"
    , recordCommand = "cargo test"
    , recordStatus = Pass
    , recordDetail = "the project's own command exited 0"
    , recordExit = Just 0
    , recordTimedOut = False
    , recordNetwork = Offline
    , recordTests = Nothing
    , recordLog = Just LogFile{logName = ident <> ".log", logBytes = BS.length logged, logSha256 = digest}
    }

spec :: Spec
spec = describe "keptLogs" $ do
  it "keeps a log the run folder holds with the sha256 the host signed, and not one it lacks or one with other bytes; a run that did not start has no log" $
    withSystemTempDirectory "dfreview-sources" $ \dir -> do
      createDirectoryIfMissing True (dir </> "logs")
      BS.writeFile (dir </> "logs" </> "a1.log") logged
      BS.writeFile (dir </> "logs" </> "a2.log") logged
      keptLogs dir [run "a1" (sha256Hex logged), run "a2" (sha256Hex "other bytes"), run "a3" (sha256Hex logged), (run "a4" ""){recordLog = Nothing}]
        `shouldReturn` ["a1.log"]

  it "keeps no log whose name leads out of the folder of logs" $
    withSystemTempDirectory "dfreview-sources" $ \dir -> do
      createDirectoryIfMissing True (dir </> "logs")
      BS.writeFile (dir </> "final.json") logged
      keptLogs dir [(run "a1" ""){recordLog = Just LogFile{logName = "../final.json", logBytes = BS.length logged, logSha256 = sha256Hex logged}}]
        `shouldReturn` []
