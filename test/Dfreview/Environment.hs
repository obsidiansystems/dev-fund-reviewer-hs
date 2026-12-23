-- | Environment variables for the specs of code that reads them, set only
-- for the length of an action, so that the examples after it see the
-- environment as it was.
module Dfreview.Environment (withVariable, withVariables, inActions) where

import Control.Exception (bracket)
import System.Environment (lookupEnv, unsetEnv)
import System.Environment.Blank qualified as Blank

-- | Run an action with an environment variable set to a value, which may be
-- empty, and set the variable back as it was afterwards.
withVariable :: String -> String -> IO a -> IO a
withVariable name value action =
  bracket (lookupEnv name) (maybe (unsetEnv name) set) $ \_ -> do
    set value
    action
  where
    -- the setEnv of System.Environment removes a variable when the value is empty
    set new = Blank.setEnv name new True

-- | Run an action with each of these environment variables set to its
-- value, and set them all back as they were afterwards.
withVariables :: [(String, String)] -> IO a -> IO a
withVariables variables action = foldr (uncurry withVariable) action variables

-- | Run an action as a GitHub Actions job runs it, with @GITHUB_ACTIONS@
-- set to @true@, and without @DFREVIEW_EXAMPLE_LISTS@, which asks for the
-- bot's example lists in place of the Fund's.
inActions :: IO a -> IO a
inActions = withVariables [("GITHUB_ACTIONS", "true"), ("DFREVIEW_EXAMPLE_LISTS", "")]
