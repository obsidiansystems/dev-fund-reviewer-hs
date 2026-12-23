-- | "Dfreview.Host.Config": the settings the service does not start with.
module Dfreview.Host.ConfigSpec (spec) where

import Control.Exception (bracket_)
import Control.Monad (forM_)
import Dfreview.Host.Config (readHostConfig)
import System.Environment (setEnv, unsetEnv)
import Test.Hspec

spec :: Spec
spec =
  describe "readHostConfig" $
    it "refuses an id that is not a whole number, and names the setting" $
      forM_ [(name, value) | name <- ["DFREVIEW_HOST_REPOSITORY_ID", "DFREVIEW_HOST_OWNER_ID"], value <- ["x", "7x"]] $ \(name, value) ->
        bracket_ (mapM_ (`setEnv` "1") settings >> setEnv name value) (mapM_ unsetEnv settings) $
          readHostConfig `shouldThrow` (== userError (name <> " is not a whole number"))
  where
    settings = ["DFREVIEW_HOST_KEY_FILE", "DFREVIEW_HOST_AUDIENCE", "DFREVIEW_HOST_REPOSITORY_ID", "DFREVIEW_HOST_OWNER_ID"]
