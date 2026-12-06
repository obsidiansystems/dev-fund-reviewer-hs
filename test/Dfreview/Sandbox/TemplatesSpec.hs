-- | The templates' commands and their refusals: an accepted cargo flag
-- list, and every argument that would start a shell construct.
module Dfreview.Sandbox.TemplatesSpec (spec) where

import Data.Text qualified as T
import Dfreview.Sandbox.Templates
import Dfreview.Types.Sandbox (RunTemplate (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Templates" $ do
  it "runs a cargo test with its features" $
    templateCommand CargoTest ["--features", "a,b", "--workspace"]
      `shouldBe` Right "cargo test --offline --features 'a,b' --workspace -- --show-output"

  it "refuses a semicolon in a cargo argument" $
    templateCommand CargoTest ["--features", "a;rm"] `shouldSatisfy` isLeft

  it "refuses a backquote in a script name" $ do
    templateCommand NodeScript ["test`id`"] `shouldSatisfy` isLeft

  it "refuses a command substitution" $ do
    templateCommand NodeScript ["$(id)"] `shouldSatisfy` isLeft

  it "takes at most twelve arguments" $ do
    templateCommand GoTest (replicate 13 "./x") `shouldSatisfy` isLeft
    templateCommand GoTest (replicate 12 "./x") `shouldSatisfy` isRight

  it "runs pytest with the verbosity the counters read" $
    templateCommand Pytest ["tests/"] `shouldBe` Right "python -m pytest -rs 'tests/' --verbosity=0"

  it "names every template and its arguments" $
    describeTemplates `shouldSatisfy` (T.isInfixOf "cargo_test")

isLeft :: Either a b -> Bool
isLeft = \case
  Left _ -> True
  Right _ -> False

isRight :: Either a b -> Bool
isRight = \case
  Right _ -> True
  Left _ -> False
