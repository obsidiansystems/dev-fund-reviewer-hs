-- | Tests of reading the project's own CI at a delivered commit.
module Dfreview.Checks.CiSpec (spec) where

import Data.Aeson (Value (..), eitherDecode)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Dfreview.Checks.Ci (CheckRun (..), CheckRuns (..), ciChecks, decideCi)
import Dfreview.Checks.TestInput (checking, outcome, sdk)
import Dfreview.StandIn (recorded)
import Dfreview.Types.Check (Check (..), Status (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)

spec :: Spec
spec = do
  describe "decideCi" decideCiSpec
  describe "ciChecks" $
    it "leaves the CI unverified while GitHub lists its check runs as still going, and when GitHub does not have the commit" $ do
      let checked answer = checking (fmap (map outcome) . ciChecks) [] [sdk] (const answer)
          asked = ["/repos/acme/sdk/commits/0123456789abcdef/check-runs?per_page=100"]
      checked (200, recorded running)
        `shouldReturn` ([(Unverified, "the project's own CI at 0123456789ab has no completed check run.")], asked)
      checked (404, Null)
        `shouldReturn` ([(Unverified, "the check runs could not be read: GitHub does not have it, or does not show it to the bot")], asked)
  where
    running =
      "{\"total_count\": 2, \"check_runs\": [{\"name\": \"build\", \"status\": \"in_progress\", \"conclusion\": null}, {\"name\": \"test\", \"status\": \"queued\", \"conclusion\": null}]}"

decideCiSpec :: Spec
decideCiSpec = do
  it "names eight of the completed runs and says how many more there are" $
    checkDetail (decideCi Map.empty sdk (CheckRuns (passed 10) 10))
      `shouldSatisfy` T.isSuffixOf "job 7 (success), job 8 (success) and 2 more."

  it "names all of eight completed runs and says of no more" $
    checkDetail (decideCi Map.empty sdk (CheckRuns (passed 8) 8))
      `shouldSatisfy` T.isSuffixOf "job 7 (success) and job 8 (success)."

  it "passes a commit whose runs were all read when one succeeded and none failed" $
    outcome (decideCi Map.empty sdk (CheckRuns [run "build" "success", run "deploy" "skipped"] 2))
      `shouldBe` (Pass, "the project's own CI at 0123456789ab has 2 completed check runs: build (success) and deploy (skipped).")

  it "says how many of the completed runs did not pass, naming each once" $
    checkDetail (decideCi Map.empty sdk (CheckRuns [run "build" "failure", run "build" "failure", run "lint" "success"] 3))
      `shouldBe` "The project's own CI at 0123456789ab has 2 of 3 completed check runs not passing: build (failure)."

  it "names four of the runs that did not pass and counts the names it leaves out, as one name can stand for several runs" $
    checkDetail (decideCi Map.empty sdk (CheckRuns [run "build" "failure", run "build" "failure", run "lint" "failure", run "test" "failure", run "docs" "failure", run "deploy" "failure"] 6))
      `shouldBe` "The project's own CI at 0123456789ab has 6 of 6 completed check runs not passing: build (failure), lint (failure), test (failure), docs (failure) and 1 more name."

  it "does not pass a commit with more runs than GitHub's answer holds, and says how many were not read" $ do
    let ci = decideCi Map.empty sdk (CheckRuns (passed 100) 120)
    checkStatus ci `shouldBe` Unverified
    checkDetail ci `shouldSatisfy` T.isInfixOf "has 100 completed check runs (20 more not read): job 1 (success)"

  it "reads GitHub's answer, a run with no conclusion yet too, and fails a commit with a failed run also when others were not read" $
    fmap (outcome . decideCi Map.empty sdk) (eitherDecode "{\"total_count\": 120, \"check_runs\": [{\"name\": \"build\", \"conclusion\": \"failure\"}, {\"name\": \"lint\", \"conclusion\": \"success\"}, {\"name\": \"docs\", \"conclusion\": null}]}")
      `shouldBe` Right (Fail, "The project's own CI at 0123456789ab has 1 of 2 completed check runs not passing (117 more not read): build (failure).")

  it "leaves a commit with no run that succeeded or no completed run unverified, and says how many were not read, if any" $
    map (outcome . decideCi Map.empty sdk) [CheckRuns [run "deploy" "skipped"] 1, CheckRuns [run "deploy" "skipped"] 3, CheckRuns [CheckRun{ciRunName = "build", ciRunConclusion = Nothing}] 4, CheckRuns [] 0]
      `shouldBe` [ (Unverified, "The project's own CI at 0123456789ab has no check run that passed: deploy (skipped).")
                 , (Unverified, "The project's own CI at 0123456789ab has no check run that passed (2 more not read): deploy (skipped).")
                 , (Unverified, "the project's own CI at 0123456789ab has no completed check run (3 more not read).")
                 , (Unverified, "the project's own CI at 0123456789ab has no completed check run.")
                 ]
  where
    run name conclusion = CheckRun{ciRunName = name, ciRunConclusion = Just conclusion}
    passed count = [run ("job " <> T.pack (show n)) "success" | n <- [1 .. count :: Int]]
