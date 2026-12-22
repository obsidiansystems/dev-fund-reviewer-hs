-- | "Dfreview.Eval.Cli": what a command of @dfreview eval@ asks for.
module Dfreview.Eval.CliSpec (spec) where

import Data.Maybe (isJust)
import Dfreview.Eval.Cli (evalCommand)
import Options.Applicative (defaultPrefs, execParserPure, getParseResult, info)
import Test.Hspec

-- | Whether @dfreview eval@ takes these arguments. The command is not run.
takes :: [String] -> Bool
takes args = isJust (getParseResult (execParserPure defaultPrefs (info evalCommand mempty) args))

spec :: Spec
spec = describe "Dfreview.Eval.Cli" $
  describe "sheet reveal" $ do
    let step1 = ["sheet", "reveal", "--step1", "step1.json"]
        published = ["--published", "https://github.com/example/repo/issues/1#issuecomment-1"]
    it "takes step 1 alone, to print its hash" $
      takes step1 `shouldBe` True

    it "takes the comment only with the run folder and where step 2 goes, and those two only with the comment" $ do
      takes (step1 <> published <> ["--run", "run", "--out", "step2.json"]) `shouldBe` True
      takes (step1 <> published <> ["--out", "step2.json"]) `shouldBe` False
      takes (step1 <> published <> ["--run", "run"]) `shouldBe` False
      takes (step1 <> ["--run", "run", "--out", "step2.json"]) `shouldBe` False
