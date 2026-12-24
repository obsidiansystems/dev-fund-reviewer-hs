-- | Whether an action leaves the environment as it was.
module Dfreview.EnvironmentSpec (spec) where

import Dfreview.Environment (inActions, withVariable)
import System.Environment (lookupEnv)
import Test.Hspec

spec :: Spec
spec = do
  describe "withVariable" $
    it "sets a variable back as it was, also one that was empty or not set" $ do
      withVariable name "" (withVariable name "set" (pure ()) >> lookupEnv name) `shouldReturn` Just ""
      (withVariable name "set" (pure ()) >> lookupEnv name) `shouldReturn` Nothing

  describe "inActions" $
    it "asks for the Fund's lists, whatever the shell asks for" $
      withVariable "DFREVIEW_EXAMPLE_LISTS" "1" (inActions (lookupEnv "DFREVIEW_EXAMPLE_LISTS")) `shouldReturn` Just ""
  where
    name = "DFREVIEW_SPEC_VARIABLE"
