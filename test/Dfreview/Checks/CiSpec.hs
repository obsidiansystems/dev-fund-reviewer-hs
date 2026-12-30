-- | Tests of reading the project's own CI at a delivered commit.
module Dfreview.Checks.CiSpec (spec) where

import Data.Aeson (Value (..), eitherDecode, object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Ci (CheckRun (..), CheckRuns (..), ciChecks, decideCi)
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.TestInput (checking, outcome, sdk)
import Dfreview.StandIn (answeringPages, pagesFrom, recorded)
import Dfreview.Text (showText)
import Dfreview.Types.Check (Check (..), Status (..), foldedDetail)
import Dfreview.Types.Milestone (Target (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)

spec :: Spec
spec = do
  describe "decideCi" decideCiSpec
  describe "ciChecks" $ do
    it "leaves the CI unverified while GitHub lists its check runs as still going, and when GitHub does not have the commit" $ do
      let checked answer = checking (fmap (map outcome) . ciChecks) [] [sdk] (const answer)
      checked (200, recorded running)
        `shouldReturn` ([(Unverified, "the project's own CI at 0123456789ab has no completed check run.")], [firstPage])
      checked (404, Null)
        `shouldReturn` ([(Unverified, "the check runs could not be read: GitHub does not have it, or does not show it to the bot")], [firstPage])

    it "decides by the check runs on every page of GitHub's answer, ten at most, and says how many it did not read" $ do
      -- the check of a commit with this many check runs, one on each page, of which the last one failed
      let checked count = do
            (gh, _) <- answeringPages (pagesFrom firstPage (map (page count) [1 .. count]))
            fst <$> checking (\input -> map outcome <$> ciChecks input{inputGitHub = gh}) [] [sdk] (const (404, Null))
          page :: Int -> Int -> Value
          page count number =
            let conclusion = if number == count then "failure" else "success" :: Text
             in object ["total_count" .= count, "check_runs" .= [object ["name" .= ("job " <> showText number), "conclusion" .= conclusion]]]
      checked 2
        `shouldReturn` [(Fail, "The project's own CI at 0123456789ab has 1 of 2 completed checks not passing: job 2 (failure). These did not fail: job 1 (success).")]
      checked 11
        `shouldReturn` [(Unverified, "the project's own CI at 0123456789ab has 10 completed checks, all with success (1 more run not read): job 1, job 2, job 3, job 4, job 5, job 6, job 7, job 8 and 2 more.")]
  where
    firstPage = "/repos/acme/sdk/commits/0123456789abcdef/check-runs?per_page=100"
    running =
      "{\"total_count\": 2, \"check_runs\": [{\"name\": \"build\", \"status\": \"in_progress\", \"conclusion\": null}, {\"name\": \"test\", \"status\": \"queued\", \"conclusion\": null}]}"

decideCiSpec :: Spec
decideCiSpec = do
  it "names eight of the completed runs and says how many more there are" $
    checkDetail (decideCi Map.empty sdk (CheckRuns (passed 10) 10))
      `shouldSatisfy` T.isSuffixOf "job 7, job 8 and 2 more."

  it "names all of eight completed runs and says of no more" $
    checkDetail (decideCi Map.empty sdk (CheckRuns (passed 8) 8))
      `shouldSatisfy` T.isSuffixOf "job 7 and job 8."

  it "says once that all of several checks succeeded, and of one check beside its name" $ do
    let detailOf runs = checkDetail (decideCi Map.empty sdk (CheckRuns runs (length runs)))
    detailOf [run "lint" "success", run "build" "success"] `shouldBe` "the project's own CI at 0123456789ab has 2 completed checks, all with success: lint and build."
    detailOf [run "lint" "success"] `shouldBe` "the project's own CI at 0123456789ab has 1 completed check: lint (success)."

  it "names only as many checks as a fold and a verdict's source, which adds the subject, have room for, and counts the others" $ do
    let found = decideCi Map.empty sdk (CheckRuns long 8)
    checkDetail found `shouldSatisfy` T.isSuffixOf "a4 and 4 more."
    T.length (checkDetail found <> " (" <> checkSubject found <> ")") `shouldSatisfy` (<= foldedDetail)

  it "passes a commit whose runs were all read when one succeeded and none failed" $
    outcome (decideCi Map.empty sdk (CheckRuns [run "build" "success", run "deploy" "skipped"] 2))
      `shouldBe` (Pass, "the project's own CI at 0123456789ab has 2 completed checks: build (success) and deploy (skipped).")

  it "counts and names a job once that passed in eight nightly runs" $
    outcome (decideCi Map.empty sdk (CheckRuns (run "lint" "success" : replicate 8 (run "build" "success")) 9))
      `shouldBe` (Pass, "the project's own CI at 0123456789ab has 2 completed checks, all with success: lint and build.")

  it "counts eight nightly runs of one failing job as one check that did not pass, beside one that passed" $
    checkDetail (decideCi Map.empty sdk (CheckRuns (run "lint" "success" : replicate 8 (run "build" "failure")) 9))
      `shouldBe` "The project's own CI at 0123456789ab has 1 of 2 completed checks not passing: build (failure). These did not fail: lint (success)."

  it "counts a check as not passing when one of its runs did not pass, though another did" $
    checkDetail (decideCi Map.empty sdk (CheckRuns [run "build" "success", run "build" "failure", run "lint" "success"] 3))
      `shouldBe` "The project's own CI at 0123456789ab has 1 of 2 completed checks not passing: build (failure). These did not fail: lint (success)."

  it "names a check once with each way its own runs did not pass" $
    checkDetail (decideCi Map.empty sdk (CheckRuns [run "build" "failure", run "build" "cancelled", run "lint" "timed_out", run "docs" "success"] 4))
      `shouldBe` "The project's own CI at 0123456789ab has 2 of 3 completed checks not passing: build (failure, cancelled) and lint (timed_out). These did not fail: docs (success)."

  it "names beside a check that failed the first eight that did not, and says how many more there are" $
    checkDetail (decideCi Map.empty sdk (CheckRuns (run "build" "failure" : run "deploy" "skipped" : passed 8) 10))
      `shouldSatisfy` T.isSuffixOf ": build (failure). These did not fail: deploy (skipped), job 1 (success), job 2 (success), job 3 (success), job 4 (success), job 5 (success), job 6 (success), job 7 (success) and 1 more."

  it "names only as many of the checks that did not fail as the comment has room for, fewer at a guessed commit, whose check a fold shows, and counts the others" $ do
    let detailAt target = checkDetail (decideCi Map.empty target (CheckRuns (run "build" "failure" : long) 9))
        folded = detailAt sdk{targetGuessed = True}
    detailAt sdk `shouldSatisfy` T.isSuffixOf "a8 (success)."
    folded `shouldSatisfy` T.isSuffixOf "a3 (success) and 5 more."
    T.length folded `shouldSatisfy` (<= foldedDetail)

  it "leaves a run of Dependabot out of the decision, whatever its result, and names it apart" $ do
    let decided runs = outcome (decideCi Map.empty sdk (CheckRuns runs (length runs)))
    decided [run "Dependabot" "failure", run "build" "success", run "Dependabot" "success", run "deploy" "skipped"]
      `shouldBe` (Pass, "the project's own CI at 0123456789ab has 2 completed checks: build (success) and deploy (skipped). Dependabot (failure, success) is not counted, since it updates dependencies and does not test the delivered code.")
    decided [run "Dependabot" "success", run "build" "failure"]
      `shouldBe` (Fail, "The project's own CI at 0123456789ab has 1 of 1 completed check not passing: build (failure). Dependabot (success) is not counted, since it updates dependencies and does not test the delivered code.")
    decided [run "Dependabot" "success"]
      `shouldBe` (Unverified, "the project's own CI at 0123456789ab has no completed check run. Dependabot (success) is not counted, since it updates dependencies and does not test the delivered code.")

  it "leaves room for the sentence on Dependabot beside the names of the checks that did not fail" $ do
    let detail = checkDetail (decideCi Map.empty sdk{targetGuessed = True} (CheckRuns (run "build" "failure" : run "Dependabot" "failure" : long) 10))
    detail `shouldSatisfy` T.isInfixOf "a1 (success) and 7 more. Dependabot (failure) is not counted"
    T.length detail `shouldSatisfy` (<= foldedDetail)

  it "names none of the checks that did not fail when there is no room for one beside those that did" $
    checkDetail (decideCi Map.empty sdk (CheckRuns [run (T.replicate 900 "a") "failure", run "lint" "success"] 2))
      `shouldSatisfy` T.isSuffixOf "a (failure)."

  it "names four of the checks that did not pass and counts the ones it leaves out, also beside one that passed" $ do
    checkDetail (decideCi Map.empty sdk (CheckRuns [run "build" "failure", run "build" "failure", run "lint" "failure", run "test" "failure", run "docs" "failure", run "deploy" "failure"] 6))
      `shouldBe` "The project's own CI at 0123456789ab has 5 of 5 completed checks not passing: build (failure), lint (failure), test (failure), docs (failure) and 1 more."
    checkDetail (decideCi Map.empty sdk (CheckRuns (run "audit" "success" : [run name "failure" | name <- ["build", "lint", "test", "docs", "deploy"]]) 6))
      `shouldBe` "The project's own CI at 0123456789ab has 5 of 6 completed checks not passing: build (failure), lint (failure), test (failure), docs (failure) and 1 more. These did not fail: audit (success)."

  it "does not pass a commit with more runs than were read, and says how many were not read" $ do
    let ci = decideCi Map.empty sdk (CheckRuns (passed 100) 120)
    checkStatus ci `shouldBe` Unverified
    checkDetail ci `shouldSatisfy` T.isInfixOf "has 100 completed checks, all with success (20 more runs not read): job 1, job 2"
    checkDetail (decideCi Map.empty sdk (CheckRuns [run "build" "failure"] 3))
      `shouldBe` "The project's own CI at 0123456789ab has 1 of 1 completed check not passing (2 more runs not read): build (failure)."

  it "reads GitHub's answer, a run with no conclusion yet too, and fails a commit with a failed run also when others were not read" $
    fmap (outcome . decideCi Map.empty sdk) (eitherDecode "{\"total_count\": 120, \"check_runs\": [{\"name\": \"build\", \"conclusion\": \"failure\"}, {\"name\": \"lint\", \"conclusion\": \"success\"}, {\"name\": \"docs\", \"conclusion\": null}]}")
      `shouldBe` Right (Fail, "The project's own CI at 0123456789ab has 1 of 2 completed checks not passing (117 more runs not read): build (failure). These did not fail: lint (success).")

  it "leaves a commit with no run that succeeded, no completed run or no run at all unverified, and says how many were not read, if any" $
    map (outcome . decideCi Map.empty sdk) [CheckRuns [run "deploy" "skipped"] 1, CheckRuns [run "deploy" "skipped"] 3, CheckRuns [CheckRun{ciRunName = "build", ciRunConclusion = Nothing}] 4, CheckRuns [] 0]
      `shouldBe` [ (Unverified, "The project's own CI at 0123456789ab has no check run that passed: deploy (skipped).")
                 , (Unverified, "The project's own CI at 0123456789ab has no check run that passed (2 more runs not read): deploy (skipped).")
                 , (Unverified, "the project's own CI at 0123456789ab has no completed check run (3 more runs not read).")
                 , (Unverified, "GitHub lists no check run at 0123456789ab.")
                 ]
  where
    run name conclusion = CheckRun{ciRunName = name, ciRunConclusion = Just conclusion}
    passed count = [run ("job " <> showText n) "success" | n <- [1 .. count :: Int]]
    -- eight checks that passed, each with a name of 61 characters
    long = [run (T.replicate 60 "a" <> showText n) "success" | n <- [1 .. 8 :: Int]]
