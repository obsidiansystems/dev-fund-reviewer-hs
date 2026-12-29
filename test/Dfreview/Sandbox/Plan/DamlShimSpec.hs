-- | The command @daml@ that phase 2 makes for the scripts of a repository:
-- what it does with its words in a shell, with a stand-in for @dpm@.
module Dfreview.Sandbox.Plan.DamlShimSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Plan.DamlScriptSpec (inShell)
import Dfreview.Sandbox.Plan.DamlShim
import System.Exit (ExitCode (..))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Plan.DamlShim" $
  describe "damlShim" $ do
    it "hands the words of daml on to dpm as they stand, one with a blank too, and ends as dpm does" $
      traverse daml ["", "test", "build --output 'my app.dar'"]
        `shouldReturn` map (ExitFailure 3,) [[], ["test"], ["build", "--output", "my app.dar"]]

    it "asks dpm for the generator of JavaScript or of Java code by its name of one word" $
      traverse daml ["codegen js app.dar -o 'my types'", "codegen java"]
        `shouldReturn` map (ExitFailure 3,) [["codegen-js", "app.dar", "-o", "my types"], ["codegen-java"]]

    it "leaves what dpm does not have for dpm to refuse, such as start or the code of another language" $
      traverse daml ["start", "codegen go app.dar", "codegen"]
        `shouldReturn` map (ExitFailure 3,) [["start"], ["codegen", "go", "app.dar"], ["codegen"]]

-- | How @daml@ ends with these words after 'damlShim', and the lines it
-- prints, in a folder that stands for @\/w@. There @dpm@ prints each word that
-- it gets on a line of its own, and exits with 3.
daml :: Text -> IO (ExitCode, [Text])
daml given =
  withSystemTempDirectory "dfreview-daml" $ \dir ->
    inShell
      dir
      [("dpm", "for word in \"$@\"; do echo \"$word\"; done\nexit 3")]
      (map (T.replace "/w/" (T.pack dir <> "/")) damlShim <> ["daml " <> given])
