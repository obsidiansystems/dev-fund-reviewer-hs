-- | Environment variables for the specs of code that reads them, set only
-- for the length of an action, so that the examples after it see the
-- environment as it was.
module Dfreview.Environment (withVariable) where

import Control.Exception (bracket)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Environment.Blank qualified as Blank

-- | Run an action with an environment variable set to a value, which may be
-- empty, and set the variable back as it was afterwards.
withVariable :: String -> String -> IO a -> IO a
withVariable name value action =
  bracket (lookupEnv name) (maybe (unsetEnv name) (setEnv name)) $ \_ -> do
    Blank.setEnv name value True
    action
