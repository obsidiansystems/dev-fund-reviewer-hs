-- | The job outputs a job sets for the workflow.
module Dfreview.ArtifactSpec (spec) where

import Dfreview.Artifact (outputLine)
import Test.Hspec

spec :: Spec
spec = do
  describe "outputLine" $ do
    it "sets a job output as one line of key=value" $
      outputLine "stop" "true" `shouldBe` Right "stop=true\n"
    it "refuses a value with a line break, which GitHub would cut or drop" $ do
      outputLine "runs" "[\n  {}\n]" `shouldBe` Left "the job output runs holds a line break"
      outputLine "runs" "a\rb" `shouldBe` Left "the job output runs holds a line break"
