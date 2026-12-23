-- | "Dfreview.Artifact": the job outputs a job sets for the workflow, and
-- the files of a run folder, read only when their bytes have the digest
-- their job gave. Also when a job takes an unsigned test result.
module Dfreview.ArtifactSpec (spec) where

import Control.Exception (bracket)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Artifact (Name (..), digestsFromEnv, fileName, outputLine, readArtifact, readOptional, writeArtifact)
import Dfreview.Job.Env (unsignedAllowed)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Environment.Blank qualified as Blank
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError, isUserError)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = do
  describe "outputLine" $ do
    it "sets a job output as one line of key=value" $
      outputLine "stop" "true" `shouldBe` Right "stop=true\n"
    it "refuses a value with a line break, which GitHub would cut or drop" $ do
      outputLine "runs" "[\n  {}\n]" `shouldBe` Left "the job output runs holds a line break"
      outputLine "runs" "a\rb" `shouldBe` Left "the job output runs holds a line break"

  describe "readArtifact" $ do
    it "reads back what writeArtifact wrote, by the digest it returned" $
      withSystemTempDirectory "dfreview-artifact" $ \dir -> do
        digest <- writeArtifact dir Checks ["yes" :: Text]
        readArtifact (Map.singleton Checks digest) dir Checks `shouldReturn` ["yes" :: Text]

    it "refuses a file with one byte changed after it was written" $
      withSystemTempDirectory "dfreview-artifact" $ \dir -> do
        digest <- writeArtifact dir Checks ["yes" :: Text]
        let path = dir </> fileName Checks
        written <- TIO.readFile path
        TIO.writeFile path (T.replace "yes" "yet" written)
        (readArtifact (Map.singleton Checks digest) dir Checks :: IO [Text]) `shouldThrow` isUserError

  describe "readOptional" $ do
    it "gives Nothing for a file that is not there only when no digest was given for it" $
      withSystemTempDirectory "dfreview-artifact" $ \dir -> do
        readOptional Map.empty dir Sandbox `shouldReturn` (Nothing :: Maybe [Text])
        (readOptional (Map.singleton Sandbox (T.replicate 64 "0")) dir Sandbox :: IO (Maybe [Text])) `shouldThrow` isDoesNotExistError

    it "refuses in GitHub Actions a file that is there with no digest, though its .sha256 file is beside it" $
      withSystemTempDirectory "dfreview-artifact" $ \dir -> do
        _ <- writeArtifact dir Sandbox ["yes" :: Text]
        inActions (readOptional Map.empty dir Sandbox :: IO (Maybe [Text])) `shouldThrow` isUserError

  describe "unsignedAllowed" $
    it "is true only outside GitHub Actions, and only when the run allows it" $ do
      inActions (unsignedAllowed True) `shouldReturn` False
      withVariable "GITHUB_ACTIONS" "" (mapM unsignedAllowed [True, False]) `shouldReturn` [True, False]

  describe "digestsFromEnv" $
    it "takes no digest from a variable that is set to the empty string" $
      withVariable "DFREVIEW_DIGEST_SANDBOX" "" (Map.member Sandbox <$> digestsFromEnv) `shouldReturn` False

-- | Run an action with an environment variable set to a value, which may be
-- empty, and set the variable back as it was afterwards.
withVariable :: String -> String -> IO a -> IO a
withVariable name value action =
  bracket (lookupEnv name) (maybe (unsetEnv name) (setEnv name)) $ \_ -> do
    Blank.setEnv name value True
    action

-- | Run an action as a GitHub Actions job runs it, with @GITHUB_ACTIONS@
-- set to @true@.
inActions :: IO a -> IO a
inActions = withVariable "GITHUB_ACTIONS" "true"
