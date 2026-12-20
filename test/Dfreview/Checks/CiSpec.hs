-- | Tests of reading the project's own CI at a delivered commit.
module Dfreview.Checks.CiSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Dfreview.Checks.Ci (CheckRun (..), CheckRuns (..), decideCi)
import Dfreview.Types.Check (Check (..), Status (..))
import Dfreview.Types.Milestone (Target (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "decideCi" $ do
  it "names eight of the completed runs and says how many more there are" $
    checkDetail (decideCi Map.empty sdk (CheckRuns [run ("job " <> T.pack (show n)) "success" | n <- [1 .. 10 :: Int]] 10))
      `shouldSatisfy` T.isSuffixOf "job 7 (success) and job 8 (success) and 2 more."

  it "says how many of the completed runs did not pass, naming each once" $
    checkDetail (decideCi Map.empty sdk (CheckRuns [run "build" "failure", run "build" "failure", run "lint" "success"] 3))
      `shouldBe` "The project's own CI at 0123456789ab has 2 of 3 check runs not passing: build (failure)."

  it "names four of the runs that did not pass and counts the names it leaves out, as one name can stand for several runs" $
    checkDetail (decideCi Map.empty sdk (CheckRuns [run "build" "failure", run "build" "failure", run "lint" "failure", run "test" "failure", run "docs" "failure", run "deploy" "failure"] 6))
      `shouldBe` "The project's own CI at 0123456789ab has 6 of 6 check runs not passing: build (failure), lint (failure), test (failure) and docs (failure) and 1 more name."

  it "does not pass a commit with more runs than GitHub's answer holds, and says how many were not read" $ do
    let ci = decideCi Map.empty sdk (CheckRuns [run ("job " <> T.pack (show n)) "success" | n <- [1 .. 100 :: Int]] 120)
    checkStatus ci `shouldBe` Unverified
    checkDetail ci `shouldSatisfy` T.isInfixOf "has 100 completed check runs (20 more not read): job 1 (success)"
  where
    sdk = Target{targetRepo = "acme/sdk", targetSha = "0123456789abcdef", targetHow = "release v1.0.0 named in the delivery report", targetGuessed = False, targetBeforeReport = True}
    run name conclusion = CheckRun{ciRunName = name, ciRunConclusion = Just conclusion}
