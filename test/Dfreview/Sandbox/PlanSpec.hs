-- | The planners of "Dfreview.Sandbox.Plan", on small repositories: which
-- package manager runs, what phase 1 fetches, and what phase 2 tests.
module Dfreview.Sandbox.PlanSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import qualified Data.Text as T
import Dfreview.Config (ContainerLimits (..), TestLimits (..))
import Dfreview.Sandbox.Localnet (Bundle (..), Versions (..))
import Dfreview.Sandbox.Plan
import Dfreview.Sandbox.Project
import Dfreview.Types.Milestone (Target (..))
import Dfreview.Types.Sandbox (PlannedRun (..), QueuedRun (..), RunTemplate (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Plan" $ do
  let target = Target {targetRepo = "example/repo", targetSha = "0123456789abcdef0123456789abcdef01234567", targetHow = "", targetGuessed = False, targetBeforeReport = True}

  it "plans npm ci and the build before the tests" $ do
    let files = filesWith [("package.json", "{\"scripts\": {\"build\": \"tsc\", \"test\": \"jest\"}}"), ("package-lock.json", "{}")]
    [run] <- pure (planRepo target files)
    plannedFetch run `shouldSatisfy` (T.isInfixOf "npm ci --ignore-scripts --no-audit --no-fund")
    plannedTest run `shouldSatisfy` (T.isInfixOf "npm run build")
    plannedTest run `shouldSatisfy` (T.isInfixOf "npm test")
    plannedTest run `shouldSatisfy` (T.isInfixOf "[dfreview] setup done")

  it "plans pnpm from the lock file" $ do
    let files = filesWith [("package.json", "{\"scripts\": {\"test\": \"vitest\"}}"), ("pnpm-lock.yaml", "")]
    [run] <- pure (planRepo target files)
    plannedFetch run `shouldSatisfy` (T.isInfixOf "corepack pnpm install --frozen-lockfile")

  it "plans cargo test of the workspace" $ do
    let files = filesWith [("Cargo.toml", "[package]\nname = \"x\"\n")]
    [run] <- pure (planRepo target files)
    plannedFetch run `shouldSatisfy` (T.isInfixOf "cargo generate-lockfile")
    plannedFetch run `shouldSatisfy` (T.isInfixOf "cargo fetch")
    plannedTest run `shouldSatisfy` (T.isInfixOf "cargo test --offline --workspace -- --show-output")

  it "plans go test of the root module" $ do
    let files = filesWith [("go.mod", "module example.com/x\n\ngo 1.26\n")]
    [run] <- pure (planRepo target files)
    plannedFetch run `shouldSatisfy` (T.isInfixOf "go mod download")
    plannedTest run `shouldSatisfy` (T.isInfixOf "go test ./...")
    plannedFetch run `shouldSatisfy` (T.isInfixOf "go126")

  it "plans pytest for a Python project" $ do
    let files =
          filesWith
            [ ("pyproject.toml", "[project]\ndependencies = [\"pydantic\"]\n[project.optional-dependencies]\ntest = [\"pytest\"]\n")
            , ("requirements.txt", "")
            ]
    [run] <- pure (planRepo target files)
    plannedFetch run `shouldSatisfy` (T.isInfixOf "pip download --only-binary=:all:")
    plannedTest run `shouldSatisfy` (T.isInfixOf "pytest --verbosity=0")

  it "plans dpm build and dpm test for Daml" $ do
    let files = filesWith [("daml.yaml", "sdk-version: 3.6.3\n")]
    [run] <- pure (planRepo target files)
    plannedTest run `shouldSatisfy` (T.isInfixOf "dpm build && dpm test")

  it "plans maven for a pom" $ do
    let files = filesWith [("pom.xml", "<project><maven.compiler.release>21</maven.compiler.release></project>")]
    [run] <- pure (planRepo target files)
    plannedFetch run `shouldSatisfy` (T.isInfixOf "mvn -B -ntp test dependency:resolve-plugins")
    plannedTest run `shouldSatisfy` (T.isInfixOf "mvn -B -ntp -o test")

  it "plans a queued run from the repository's fetch and the template's command" $ do
    let files = filesWith [("Cargo.toml", "[package]\n")]
        queued = QueuedRun {queuedId = "a1", queuedRepo = "example/repo", queuedTemplate = CargoTest, queuedArgs = ["--features", "a,b"], queuedLocalnet = False}
    case planQueued versions target files queued of
      Right run -> do
        plannedFetch run `shouldSatisfy` (T.isInfixOf "cargo generate-lockfile")
        plannedTest run `shouldSatisfy` (T.isInfixOf "cargo test --offline --features 'a,b' -- --show-output")
      Left refusal -> expectationFailure (show refusal)

  it "refuses a queued run whose repository the plan does not clone" $ do
    let bad = target {targetRepo = "../escape"}
        queued = QueuedRun {queuedId = "a1", queuedRepo = "../escape", queuedTemplate = GoTest, queuedArgs = [], queuedLocalnet = False}
    isLeft (planQueued versions bad emptyFiles queued) `shouldBe` True

  it "quotes the repository and the reference of every clone" $ do
    let command = cloneCommand "example/repo" "v1.2.3"
    command `shouldSatisfy` (T.isInfixOf "https://github.com/example/repo.git")
    command `shouldSatisfy` (T.isInfixOf "SHA=")

  it "plans no run for a repository or commit it does not clone" $ do
    planRepo target {targetRepo = "has space"} emptyFiles `shouldBe` []
    planRepo target {targetSha = "rm -rf /"} emptyFiles `shouldBe` []

  it "plans at most the limits say" $ do
    let files = filesWith [("Cargo.toml", "[package]\n")]
        targets = [target {targetRepo = "example/r" <> T.pack (show n)} | n <- [1 .. 12 :: Int]]
        limits = defaultLimits
    length (planAll limits versions (const (Just files)) targets []) `shouldSatisfy` (<= 8)

isLeft :: Either a b -> Bool
isLeft = \case
  Left _ -> True
  Right _ -> False

filesWith :: [(FilePath, Text)] -> ProjectFiles
filesWith files = ProjectFiles (Map.fromList files)

defaultLimits :: TestLimits
defaultLimits =
  TestLimits
    { testMinutesPerReview = 60
    , testMinutesPerStep = 15
    , testPlannedRuns = 8
    , testAgentRuns = 4
    , testContainer = ContainerLimits 4 8 4096 2 50
    , testDiskGiB = 30
    }

versions :: Versions
versions =
  Versions
    { versionsMainnet = "0.9.3"
    , versionsPinned = Map.fromList [(version, Bundle "https://example.org/bundle.tar.gz" "") | version <- ["0.6.11", "0.9.3", "0.9.4"]]
    }
