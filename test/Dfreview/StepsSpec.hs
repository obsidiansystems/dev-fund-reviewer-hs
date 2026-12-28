-- | Steps that can fail: what starts after one that failed, and what one
-- that threw says.
module Dfreview.StepsSpec (spec) where

import Data.Text (Text)
import Data.Text.IO qualified as TIO
import Dfreview.Steps (andThen, orWhy)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Steps" $ do
  describe "andThen" $
    it "gives the next step what this one gave, and starts none after one that failed" $ do
      (pure (Right 'a') `andThen` \given -> pure (Right [given, 'b'])) `shouldReturn` Right "ab"
      (pure (Left "no disk") `andThen` \() -> ioError (userError "started")) `shouldReturn` (Left "no disk" :: Either Text ())

  describe "orWhy" $
    it "gives what the action gave, or says what could not be done and why, without the path" $ do
      orWhy "its log could not be read" (pure 'a') `shouldReturn` Right 'a'
      orWhy "its log could not be read" (TIO.readFile "no-such-folder/plan-4f1c.log")
        `shouldReturn` Left "its log could not be read: No such file or directory"
