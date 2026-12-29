-- | The commands that run a Daml package's scripts on a sandbox: as the
-- comment shows them, and what they do in a shell, with stand-ins for @dpm@
-- and @timeout@.
module Dfreview.Sandbox.Plan.DamlScriptSpec (spec, inShell) where

import Data.Foldable (forM_)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Sandbox.Plan.Common (chain)
import Dfreview.Sandbox.Plan.DamlScript
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import System.Process (readProcessWithExitCode)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Plan.DamlScript" $ do
  describe "scriptsCommand" $
    it "shows the build, the sandbox and the scripts, and not how the scripts wait" $
      scriptsCommand
        `shouldBe` "dpm build && { dpm sandbox --static-time & } && dpm script --all --static-time --ledger-host localhost --ledger-port 6865 --upload-dar true --dar .daml/dist/*.dar"

  describe "scriptsRun" $ do
    it "runs the scripts of the DAR it has just built, and of no other in the folder, once the sandbox has started, and ends with their exit code" $
      runWith "shift; exec \"$@\""
        `shouldReturn` (ExitFailure 3, [sandboxStarted, T.replace "*" "new" (snd (T.breakOnEnd "dpm " scriptsCommand))])

    it "runs no script when the sandbox has not started after two minutes, and prints what the sandbox said" $
      runWith "until [ -s sandbox.log ]; do sleep 1; done; echo \"$1 seconds\"; exit 124"
        `shouldReturn` (ExitFailure 1, ["120 seconds", sandboxNotStarted, "starting"])

-- | How commands end in a shell, and the lines they print, when each of these
-- programs, written into this folder as a script of these commands, stands for
-- the real one.
inShell :: FilePath -> [(FilePath, Text)] -> [Text] -> IO (ExitCode, [Text])
inShell dir programs commands = do
  forM_ programs $ \(program, script) -> do
    TIO.writeFile (dir </> program) ("#!/bin/sh\n" <> script <> "\n")
    setFileMode (dir </> program) 0o755
  let command = chain (("export PATH=" <> T.pack dir <> ":$PATH") : commands)
  (code, printed, _) <- readProcessWithExitCode "sh" ["-c", T.unpack command] ""
  pure (code, T.lines (T.pack printed))

-- | How 'scriptsRun' ends, and the lines it prints, in the folder of a package
-- that holds a DAR already. There the commands given stand for @timeout@, the
-- scripts exit with 3, and the folder is @\/tmp@ as well.
runWith :: Text -> IO (ExitCode, [Text])
runWith timeout =
  withSystemTempDirectory "dfreview-scripts" $ \dir ->
    let folder = T.pack dir
        prepared = ["cd " <> folder, "mkdir -p .daml/dist", "touch .daml/dist/old.dar"]
     in inShell dir [("dpm", dpm), ("timeout", timeout)] (prepared <> [T.replace "/tmp/" (folder <> "/") scriptsRun])
  where
    dpm =
      T.unlines
        [ "case $1 in"
        , "  build) mkdir -p .daml/dist; touch .daml/dist/new.dar;;"
        , "  sandbox) echo ports > \"$4\"; echo starting;;"
        , "  script) echo \"$@\"; exit 3;;"
        , "esac"
        ]
