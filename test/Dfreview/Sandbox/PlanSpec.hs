-- | The commands that "Dfreview.Sandbox.Plan" writes for small
-- repositories: what phase 1 downloads, and what phase 2 runs and where.
module Dfreview.Sandbox.PlanSpec (spec, limits, filesWith, needing, takes, remoteDar) where

import Data.Aeson (Value (..), object, (.=))
import Data.Either (isRight)
import Data.Foldable (forM_)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config.Limits (ContainerLimits (..), TestLimits (..))
import Dfreview.Job.Sandbox (filesAt)
import Dfreview.Regex (matches, regex)
import Dfreview.Sandbox.Localnet (Bundle (..), Versions (..))
import Dfreview.Sandbox.Plan
import Dfreview.Sandbox.Plan.Cabal (targetsCommand)
import Dfreview.Sandbox.Plan.Common (LangPlan (..), chain, emptyPlan, nodeToolchain, ownLine, shimsOnPath, withShims, writeLines)
import Dfreview.Sandbox.Plan.Daml (damlPlan, folderPlan, foldersPlan, withDaml)
import Dfreview.Sandbox.Plan.DamlNeededSpec (buildOf)
import Dfreview.Sandbox.Plan.DamlPackages (fetchWords, packageFiles)
import Dfreview.Sandbox.Plan.DamlScript (scriptsCommand, scriptsRun)
import Dfreview.Sandbox.Plan.DamlShim (damlShim)
import Dfreview.Sandbox.Plan.Node (layoutSetting, neitherScript, nodeMajor, npmFetch, scriptRun)
import Dfreview.Sandbox.Plan.Python (declaredRequirements, requirementLines, wheelPlan)
import Dfreview.Sandbox.Plan.Rust (ToolchainPin (..), toolchainPin)
import Dfreview.Sandbox.Project
import Dfreview.Sandbox.SigningSpec (samplePlan)
import Dfreview.StandIn (Call (..), asking)
import Dfreview.Types.Claim (Ecosystem (..), PackageVersion (..))
import Dfreview.Types.Milestone (Target (..))
import Dfreview.Types.Sandbox (Plan (planPackages, planTargets), PlannedRun (..), QueuedRun (..), Rerun (..), RunTemplate (..))
import Dfreview.Types.Sandbox qualified as Sandbox
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Plan" $ do
  let planned files = planRepo ["3.6.3"] target (filesWith files)
      -- the same, when GitHub listed the paths of these files and of some others
      listed others files = planRepo ["3.6.3"] target (filesWith files){projectPaths = Just (Set.fromList (others <> map fst files))}
      -- every phase 2 starts in the repository, with the held files back
      inRepository = "cd /w/src && if [ -d /w/held ]; then cp -a /w/held/. /w/src/; fi && "
      -- the command that the comment shows for a Rust project whose workflow has a job of these steps
      rustCommand steps = map plannedCommand (planned [("Cargo.toml", "[package]\n"), (".github/workflows/ci.yml", workflowWith steps)])

  describe "the clone" $ do
    it "fetches exactly the delivered commit and prints what it checked out" $ do
      let command = cloneCommand "example/repo" (targetSha target)
      command `shouldSatisfy` T.isInfixOf "git fetch -q --depth 1 origin '0123456789abcdef0123456789abcdef01234567'"
      command `shouldSatisfy` T.isInfixOf "echo \"SHA=$(git rev-parse FETCH_HEAD)\""
      command `shouldSatisfy` T.isInfixOf "'https://github.com/example/repo.git'"

    it "moves aside the files that could redirect a download or run the repository's code" $ do
      let command = cloneCommand "example/repo" "v1.2.3"
      command `shouldSatisfy` T.isInfixOf "for f in '.cargo/config' '.cargo/config.toml' '.npmrc' '.yarnrc' '.yarnrc.yml' '.pnpmfile.cjs'"
      command `shouldSatisfy` T.isInfixOf "mv \"$f\" \"/w/held/$f\""

    it "plans no run for a repository or commit whose name is not safe on a command line" $ do
      planRepo [] target{targetRepo = "has space"} emptyFiles `shouldBe` []
      planRepo [] target{targetSha = "rm -rf /"} emptyFiles `shouldBe` []

  describe "cloneable" $
    it "holds for a repository at a commit or a tag, and not where the name of the repository or of the commit is not safe on a command line" $
      map cloneable [target, target{targetSha = "v1.2.3"}, target{targetRepo = "../escape"}, target{targetSha = "--upload-pack=x"}]
        `shouldBe` [True, True, False, False]

  describe "a repository's own runs" $ do
    it "runs cargo in the repository, with the image's Rust when nothing is pinned" $ do
      [run] <- pure (planned [("Cargo.toml", "[package]\nname = \"x\"\n")])
      plannedFetch run `shouldSatisfy` T.isSuffixOf "done && cargo generate-lockfile && cargo fetch"
      plannedTest run `shouldBe` inRepository <> "cargo test --offline --workspace -- --show-output"
      plannedSources run `shouldBe` ["source", "rust"]
      plannedCommand run `shouldBe` "cargo test"

    it "installs a pinned Rust toolchain in phase 1 and uses it in both phases" $ do
      [run] <- pure (planned [("Cargo.toml", "[package]\n"), ("Cargo.lock", ""), ("rust-toolchain.toml", "[toolchain]\nchannel = \"1.80.0\"\ncomponents = [\"clippy\"]\n")])
      let toolchain = "export PATH=/opt/toolchains/rustup/bin:$PATH RUSTUP_HOME=/w/rustup RUSTUP_TOOLCHAIN=1.80.0"
      plannedFetch run `shouldSatisfy` T.isSuffixOf (toolchain <> " && rustup toolchain install --no-self-update --profile minimal 1.80.0 --component clippy && cargo fetch")
      plannedTest run `shouldBe` inRepository <> toolchain <> " && cargo test --offline --workspace -- --show-output"

    it "tests a Rust project with all features when a workflow of the repository does, also one in a folder, and not for a comment, the flag of another command, the tests of some packages or those on nightly Rust" $ do
      [run] <- pure (listed [] [("cli/Cargo.toml", "[package]\n"), (".github/workflows/ci.yaml", workflowWith ["run: cargo test --all-features"])])
      plannedTest run `shouldSatisfy` T.isSuffixOf " && cd 'cli' && cargo test --offline --workspace --all-features -- --show-output"
      let shown command = rustCommand ["run: " <> command]
      map shown ["cargo test --no-run --all-features", "cargo nextest run --all-features", "cargo +stable test --all-features", "|\n        cargo test \\\n          --all-features"]
        `shouldBe` replicate 4 ["cargo test --all-features"]
      let others =
            [ "cargo test"
            , "# cargo test --all-features"
            , "cargo test # not --all-features"
            , "cargo test && cargo clippy --all-features"
            , "cargo test; cargo clippy --all-features"
            , "cargo test -p acme-cli --all-features"
            , "cargo test --all-features --package acme-cli"
            , "cargo test --workspace --exclude acme-cli --all-features"
            , "cargo test --manifest-path cli/Cargo.toml --all-features"
            , "cargo +nightly test --all-features"
            , "cargo test -Zminimal-versions --all-features"
            , T.replicate 1100 "cargo test "
            ]
      map shown others `shouldBe` (["cargo test"] <$ others)

    it "takes that flag from what the steps of a workflow run, also when a command is folded over two lines or another step is for nightly Rust, and not from a step's name, a step that runs only on nightly Rust or one after a step that installs it" $ do
      let flagged = "run: cargo test --all-features"
          onNightly step = step <> "\n      if: matrix.rust == 'nightly'"
          counted =
            [ ["run: >-\n        cargo test\n        --all-features"]
            , [flagged, "run: rustup default nightly"]
            , [onNightly "run: cargo bench", flagged]
            , [flagged <> "\n      timeout-minutes: 30"]
            ]
          others =
            [ ["name: cargo test --all-features"]
            , [onNightly flagged]
            , [flagged <> "\n      env: {RUSTUP_TOOLCHAIN: nightly}"]
            , ["uses: example/rust-toolchain@nightly", flagged]
            , ["uses: example/rust-toolchain@v1\n      with: {toolchain: nightly}", flagged]
            ]
      map rustCommand counted `shouldBe` (["cargo test --all-features"] <$ counted)
      map rustCommand others `shouldBe` (["cargo test"] <$ others)

    it "gives its own run of a Rust project, and no requested one, the packages of the lock file that cargo does not download, but for a name that is not safe in a command" $ do
      let package name = "[[package]]\nname = \"" <> name <> "\"\nversion = \"0.1.0\"\n"
          lock = foldMap package ["acme-cli", "acme-core", "$(id)", "serde"] <> "source = \"registry+https://github.com/rust-lang/crates.io-index\"\n"
          workspace = ("Cargo.toml", "[workspace]\n")
      map (concatMap plannedMembers . planned . (workspace :)) [[("Cargo.lock", lock)], [("Cargo.lock", "version = 4\n")], []]
        `shouldBe` [["acme-cli", "acme-core"], [], []]
      fmap plannedMembers (planQueued versions [] target (filesWith [workspace, ("Cargo.lock", lock)]) (queued CargoTest [])) `shouldBe` Right []

    it "runs npm ci without scripts, npm install when that fails, then the scripts, the build and the tests offline" $ do
      [run] <- pure (planned [("package.json", "{\"scripts\": {\"build\": \"tsc\", \"test\": \"jest\"}}"), ("package-lock.json", "{}")])
      plannedFetch run `shouldSatisfy` T.isSuffixOf " \"/w/held${PWD#/w/src}/.npmrc\" > .npmrc || true; fi && { npm ci --ignore-scripts --no-audit --no-fund || { echo '[dfreview] npm ci failed, so npm install runs'; npm install --ignore-scripts --no-audit --no-fund; }; }"
      plannedTest run
        `shouldBe` inRepository
          <> "export PATH=/opt/toolchains/node22/bin:$PATH npm_config_nodedir=/opt/toolchains/node22"
          <> " && npm rebuild && npm run --if-present prepare && echo '[dfreview] setup done'"
          <> " && { npm run build; echo '[dfreview] build exited' $?; } && npm test"
      plannedCommand run `shouldBe` "npm run build; npm test"
      plannedSources run `shouldBe` ["source", "npm"]
      [shrinkwrapped] <- pure (planned [("package.json", "{}"), ("npm-shrinkwrap.json", "{}")])
      plannedFetch shrinkwrapped `shouldSatisfy` T.isInfixOf " && { npm ci "

    it "runs a Node project in both phases on the Node of the image that its .nvmrc asks for" $ do
      [run] <- pure (planned [("package.json", "{\"scripts\": {\"test\": \"jest\"}}"), (".nvmrc", "26\n")])
      let node26 = " && export PATH=/opt/toolchains/node26/bin:$PATH npm_config_nodedir=/opt/toolchains/node26 && "
      plannedFetch run `shouldSatisfy` T.isInfixOf node26
      plannedTest run `shouldSatisfy` T.isInfixOf node26

    it "installs with the settings of the project's .npmrc that lay out node_modules, and with no line that moves a download or runs code" $ do
      [run] <- pure (planned [("package.json", "{}")])
      plannedFetch run `shouldSatisfy` T.isInfixOf ("; then grep -E '" <> layoutSetting <> "' ")
      plannedFetch run `shouldSatisfy` T.isSuffixOf " > .npmrc || true; fi && npm install --ignore-scripts --no-audit --no-fund"
      let kept = matches (regex layoutSetting)
      filter (not . kept) ["shamefully-hoist=true", "public-hoist-pattern[]=*eslint*", "legacy-peer-deps = true", "node-linker=hoisted\r", "link-workspace-packages=deep", "install-strategy=nested", "resolution-mode=highest"] `shouldBe` []
      filter kept ["registry=https://npm.example.com/", "@acme:registry=https://npm.example.com/", "//npm.example.com/:_authToken=x", "script-shell=./x.sh", "shamefully-hoist=true registry=https://npm.example.com/", "public-hoist-pattern[]=$(id)"]
        `shouldBe` []

    it "uses pnpm when the repository has pnpm's lock file" $ do
      [run] <- pure (planned [("package.json", "{\"scripts\": {\"test\": \"vitest\"}}"), ("pnpm-lock.yaml", "")])
      plannedFetch run `shouldSatisfy` T.isInfixOf "corepack enable --install-directory /w/shims"
      plannedFetch run `shouldSatisfy` T.isSuffixOf "corepack pnpm install --frozen-lockfile --ignore-scripts --ignore-pnpmfile"
      plannedTest run `shouldSatisfy` T.isInfixOf (" && " <> shimsOnPath <> " && corepack pnpm rebuild && ")
      plannedTest run `shouldSatisfy` T.isSuffixOf "echo '[dfreview] setup done' && corepack pnpm test"

    it "installs with the Yarn release that .yarnrc.yml points at, through corepack, when package.json names none" $ do
      let releases =
            [ ("yarnPath: .yarn/releases/yarn-4.1.0.cjs\n", "4.1.0", "--mode=skip-build")
            , ("yarnPath: .yarn/releases/yarn-4.0.0-rc.50.cjs\n", "4.0.0-rc.50", "--mode=skip-build")
            , ("nodeLinker: node-modules\n\nyarnPath: \"./.yarn/releases/yarn-2.4.3.cjs\"\n", "2.4.3", "--skip-builds")
            , ("yarnPath: .yarn/releases/yarn-2.0.0-rc.29.js\n", "2.0.0-rc.29", "--skip-builds")
            ]
      forM_ releases $ \(settings, release, noScripts) -> do
        [run] <- pure (planned [("package.json", "{\"scripts\": {\"test\": \"jest\"}}"), ("yarn.lock", ""), (".yarnrc.yml", settings)])
        plannedFetch run `shouldSatisfy` T.isInfixOf (" && corepack install -g yarn@" <> release <> " && ")
        plannedFetch run `shouldSatisfy` T.isSuffixOf (" && corepack yarn install --immutable " <> noScripts)
        plannedTest run `shouldSatisfy` T.isSuffixOf " && corepack yarn install --immutable && echo '[dfreview] setup done' && corepack yarn test"
        plannedSources run `shouldBe` ["source", "npm", "yarn"]

    it "takes the Yarn release that package.json names before the one of .yarnrc.yml, and npm for Yarn 1, for a project of npm's, or when neither names a release" $ do
      let commands field release = [(plannedCommand run, "corepack install" `T.isInfixOf` plannedFetch run) | run <- planned [("package.json", "{" <> field <> "\"scripts\": {\"test\": \"jest\"}}"), (".yarnrc.yml", "yarnPath: .yarn/releases/yarn-" <> release <> ".cjs\n")]]
      commands "\"packageManager\": \"yarn@4.6.0\", " "4.1.0" `shouldBe` [("corepack yarn test", False)]
      commands "\"packageManager\": \"yarn@1.22.22\", " "4.1.0" `shouldBe` [("npm test", False)]
      map (commands "") ["1.22.22", "berry"] `shouldBe` replicate 2 [("npm test", False)]
      commands "\"packageManager\": \"npm@10.9.0\", " "4.1.0" `shouldBe` [("npm test", False)]
      map plannedCommand (planned [("package.json", "{\"scripts\": {\"test\": \"jest\"}}"), ("package-lock.json", "{}"), (".yarnrc.yml", "yarnPath: .yarn/releases/yarn-4.1.0.cjs\n")]) `shouldBe` ["npm test"]

    it "installs with the pnpm or the Yarn that package.json names, and by no lock file when the project has none" $ do
      let installs manager = [snd (T.breakOnEnd " && " (plannedFetch run)) | run <- planned [("package.json", "{\"packageManager\": \"" <> manager <> "\"}")]]
      installs "pnpm@9.15.0" `shouldBe` ["corepack pnpm install --ignore-scripts --ignore-pnpmfile"]
      installs "yarn@4.6.0" `shouldBe` ["corepack yarn install --no-immutable --mode=skip-build"]

    it "only builds a Node project with no test script or the one that npm init writes, and only downloads the dependencies of one with no build script either, whose log says so" $ do
      [built] <- pure (planned [("package.json", "{\"scripts\": {\"build\": \"tsc\"}}")])
      plannedCommand built `shouldBe` "npm run build"
      plannedTest built `shouldSatisfy` T.isSuffixOf "echo '[dfreview] setup done' && npm run build"
      map plannedCommand (planned [("package.json", "{\"scripts\": {\"build\": \"tsc\", \"test\": \"echo \\\"Error: no test specified\\\" && exit 1\"}}")]) `shouldBe` ["npm run build"]
      [run] <- pure (planned [("package.json", "{\"name\": \"x\"}")])
      plannedFetch run `shouldSatisfy` T.isSuffixOf "npm install --ignore-scripts --no-audit --no-fund"
      plannedTest run `shouldBe` ""
      plannedCommand run `shouldBe` "npm install"
      map (T.isInfixOf ("echo '[dfreview] " <> neitherScript <> "' && ") . plannedFetch) [built, run] `shouldBe` [False, True]

    it "runs go test with a line for each test, and with downloads, checksum lookups and go test's own time limit switched off" $ do
      [run] <- pure (planned [("go.mod", "module example.com/x\n\ngo 1.26\n")])
      plannedFetch run `shouldSatisfy` T.isSuffixOf "export PATH=/opt/toolchains/go126/bin:$PATH GOTOOLCHAIN=auto GOWORK=off && go mod download"
      plannedTest run `shouldSatisfy` T.isSuffixOf "export GOFLAGS='-mod=mod -timeout=0' GOPROXY=off GOSUMDB=off && go test -v ./..."

    it "downloads a Python project's declared requirements as wheels, and installs them offline" $ do
      [run] <- pure (planned [("pyproject.toml", "[project]\ndependencies = [\"pydantic>=2\"]\n[project.optional-dependencies]\ntest = [\"pytest\"]\n")])
      plannedFetch run `shouldSatisfy` T.isSuffixOf "python -m pip download --only-binary=:all: --dest /w/wheels 'setuptools' 'wheel' 'pydantic>=2' 'pytest'"
      plannedTest run `shouldSatisfy` T.isInfixOf "pip install --no-index --find-links /w/wheels --no-build-isolation ."
      plannedTest run `shouldSatisfy` T.isSuffixOf "echo '[dfreview] setup done' && python -m pytest --verbosity=0"

    it "runs pip's download outside the repository, so that none of its files runs while the network is reachable" $ do
      [run] <- pure (planned [("setup.py", "")])
      plannedFetch run `shouldSatisfy` T.isInfixOf " && cd /w && python -m pip download "

    it "puts the image's Daml SDK on the PATH for a project that pins it" $ do
      [run] <- pure (planned [("daml.yaml", "sdk-version: 3.6.3\n")])
      plannedTest run `shouldBe` inRepository <> "export DPM_HOME=/opt/dpm/3.6.3 PATH=/opt/dpm/3.6.3/bin:$PATH && dpm build && dpm test"
      plannedSources run `shouldBe` ["source"]

    it "uses the newest Daml SDK of the image for a project that pins none, and does not run it when the image has none" $ do
      let unpinned images = planRepo images target (filesWith [("daml.yaml", "name: demo\n")])
      map plannedTest (unpinned ["3.4.11", "3.6.3"])
        `shouldBe` [inRepository <> "export DPM_HOME=/opt/dpm/3.6.3 DPM_SDK_VERSION=3.6.3 PATH=/opt/dpm/3.6.3/bin:$PATH && dpm build && dpm test"]
      map plannedSkip (unpinned []) `shouldBe` [Just "the test environment's image has no Daml SDK"]

    it "installs another Daml SDK 3 in phase 1" $ do
      [run] <- pure (planned [("daml.yaml", "sdk-version: 3.7.1\n")])
      plannedFetch run `shouldSatisfy` T.isSuffixOf "export DPM_HOME=/w/dpm PATH=/opt/dpm/3.6.3/bin:$PATH && dpm install 3.7.1"
      plannedSources run `shouldBe` ["source", "daml"]

    it "installs the SDK that each package of a multi-package project pins in its own folder, and does not run the project when one pins SDK 2 or a version that it cannot read" $ do
      let project sdk = [("multi-package.yaml", "packages:\n  - ./main\n  - ./test\n"), ("main/daml.yaml", "sdk-version: 3.6.3\n"), ("test/daml.yaml", "sdk-version: " <> sdk <> "\n")]
      packageFiles (filesWith (project "3.4.11")) `shouldBe` ["main/daml.yaml", "test/daml.yaml"]
      [run] <- pure (planned (project "3.4.11"))
      plannedFetch run `shouldSatisfy` T.isSuffixOf "export DPM_HOME=/w/dpm PATH=/opt/dpm/3.6.3/bin:$PATH && dpm install 3.6.3 && dpm install 3.4.11"
      map plannedSkip (planned (project "2.10.0")) `shouldBe` [Just "the project pins Daml SDK 2.10.0, and the test environment runs SDK 3 only"]
      map plannedSkip (planned (project "$(id)")) `shouldBe` [Just "the project pins a Daml SDK version that the review could not read"]

    it "builds the Daml packages of folders together, in a multi-package.yaml that phase 2 writes, and tests each in its folder" $ do
      [run] <- pure (listed ["vendor/dars/token.dar"] [("trading/daml.yaml", "sdk-version: 3.7.1\ndependencies:\n  - daml-prim\n"), ("tests/daml.yaml", "sdk-version: 3.7.1\ndata-dependencies:\n  - ../trading/.daml/dist/trading-1.0.0.dar\n  - ../vendor/dars/token.dar\n")])
      plannedFetch run `shouldSatisfy` T.isSuffixOf ":$PATH && dpm install 3.7.1"
      plannedTest run `shouldSatisfy` T.isInfixOf "printf '%s\\n' 'packages:' '  - ./tests' '  - ./trading' > multi-package.yaml && dpm build --all"
      plannedTest run `shouldSatisfy` T.isInfixOf "(cd './trading' && dpm test)"

    it "builds first the packages whose DARs the delivery's packages take, each after those it needs and with the SDK it pins, and neither lists nor tests them" $ do
      let commands files = [(snd (T.breakOnEnd " && " (plannedFetch run)), snd (T.breakOnEnd "$PATH && " (plannedTest run))) | run <- planRepo ["3.6.3"] target files]
          first package dar = buildOf package dar <> " && "
          tested = "dpm build --all && dfr_failed=0 && { echo '[dfreview] dpm test in ./app'; (cd './app' && dpm test) || dfr_failed=1; } && [ \"$dfr_failed\" = 0 ]"
      commands (needing ["vendor/b", "vendor/a"] [("app/daml.yaml", takes ["../vendor/b/.daml/dist/b-current.dar"]), ("vendor/a/daml.yaml", "sdk-version: 3.7.1\n"), ("vendor/b/daml.yaml", takes ["../a/.daml/dist/a-current.dar"])])
        `shouldBe` [("dpm install 3.7.1", first "vendor/a" "a-current.dar" <> first "vendor/b" "b-current.dar" <> "printf '%s\\n' 'packages:' '  - ./app' > multi-package.yaml && " <> tested)]
      commands (needing ["vendor/a"] [("daml.yaml", "sdk-version: 3.7.1\n" <> takes ["vendor/a/.daml/dist/a.dar"]), ("vendor/a/daml.yaml", "")])
        `shouldBe` [("dpm install 3.7.1", first "vendor/a" "a.dar" <> "dpm build && dpm test")]

    it "builds first also a package of the delivery whose DAR is taken by one that is built for its DAR alone, and else leaves the order to dpm" $ do
      let files = needing ["vendor/b"] [("app/daml.yaml", takes ["../vendor/b/.daml/dist/b.dar"]), ("lib/daml.yaml", ""), ("vendor/b/daml.yaml", takes ["../../lib/.daml/dist/lib.dar"])]
      langSetup <$> foldersPlan ["3.6.3"] files
        `shouldBe` Just [buildOf "lib" "lib.dar", buildOf "vendor/b" "b.dar", "printf '%s\\n' 'packages:' '  - ./app' '  - ./lib' > multi-package.yaml"]
      langSetup <$> foldersPlan ["3.6.3"] (needing [] [("app/daml.yaml", takes ["../lib/.daml/dist/lib.dar"]), ("lib/daml.yaml", "")])
        `shouldBe` Just ["printf '%s\\n' 'packages:' '  - ./app' '  - ./lib' > multi-package.yaml"]

    it "does not run the Daml packages of folders when none of them has the DARs that it takes, and says when a package left out builds one" $ do
      let absent dar = [Just ("a Daml package takes " <> dar <> ", which the repository does not hold at the delivered commit" <> fetchWords dar)]
      map plannedSkip (listed [] [("dapp/daml/daml.yaml", "data-dependencies:\n  - ./deps/token.dar\n")]) `shouldBe` absent "dapp/daml/deps/token.dar"
      map plannedSkip (listed ["token.dar"] [("a/daml.yaml", "dependencies:\n  - ../../../token.dar\n")]) `shouldBe` absent "../../token.dar"
      map plannedSkip (planned [("a/daml.yaml", "dependencies:\n  - token.dar\n")]) `shouldBe` absent "a/token.dar"
      map plannedSkip (listed [] [("a/daml.yaml", "dependencies:\n  - ../k/.daml/dist/k-1.0.0.dar\n")]) `shouldBe` absent "k/.daml/dist/k-1.0.0.dar"
      map plannedSkip (listed ["k/daml.yaml"] [("a/daml.yaml", takes ["../k/.daml/dist/k-1.0.0.dar"])])
        `shouldBe` [Just "a Daml package takes k/.daml/dist/k-1.0.0.dar, which comes from a package that the review does not build"]
      map plannedSkip (planRepo ["3.6.3"] target (needing ["vendor/b"] [("a/daml.yaml", takes ["../vendor/b/.daml/dist/b.dar"]), ("vendor/b/daml.yaml", takes ["token.dar"])]))
        `shouldBe` absent "vendor/b/token.dar"

    it "does not run a Daml package whose source the repository does not hold, in the root or in a folder, when GitHub listed its paths" $ do
      let absent = [Just "a Daml package's source is daml, which the repository does not hold at the delivered commit"]
          root source = [("daml.yaml", "source: " <> source <> "\n")]
      map plannedSkip (listed ["src/cli.ts", "daml.config.js"] (root "daml")) `shouldBe` absent
      map plannedSkip (listed [] [("pool/daml.yaml", "source: ../daml\n")]) `shouldBe` absent
      map (map plannedSkip . listed ["daml/Main.daml"] . root) ["daml", "./daml/Main.daml", "."] `shouldBe` [[Nothing], [Nothing], [Nothing]]
      map plannedSkip (planned (root "daml")) `shouldBe` [Nothing]

    it "does not run a project that pins Daml SDK 2, and says why" $ do
      [run] <- pure (planned [("daml.yaml", "sdk-version: 2.10.0\n")])
      plannedSkip run `shouldBe` Just "the project pins Daml SDK 2.10.0, and the test environment runs SDK 3 only"
      map plannedSkip (planned [("multi-package.yaml", "sdk-version: 2.10.0\n")]) `shouldBe` [plannedSkip run]

    it "does not run a Daml project whose multi-package.yaml gives no packages it can build, in the root or in a folder, unless the root is a package itself" $ do
      let lists = ["packages:\n  - ./main\n  - ../elsewhere\n", "packages:\n  - ./my pool\n", "packages:\n  - /main\n", "packages: []\n", "sdk-version: 3.6.3\n"]
          skips others folder = [map plannedSkip (planned ((folder <> "multi-package.yaml", list) : others)) | list <- lists]
          why = Just "the project's multi-package.yaml does not list its packages as plain paths inside the repository"
      map (skips []) ["", "dapp/"] `shouldBe` replicate 2 ([why] <$ lists)
      skips [("daml.yaml", "")] "" `shouldBe` ([Nothing] <$ lists)
      map plannedSkip (planned [("dapp/multi-package.yaml", "packages:\n  - ./main\n")])
        `shouldBe` [Just "the project's multi-package.yaml lists dapp/main, where the repository holds no daml.yaml at the delivered commit"]
      map plannedSkip (planned [("dapp/multi-package.yaml", "packages:\n  - ./main\n"), ("dapp/main/daml.yaml", "")]) `shouldBe` [Nothing]

    it "tests each package of a multi-package Daml project in its own folder" $ do
      [run] <- pure (planned [("multi-package.yaml", "packages:\n  - ./main\n  - ./test\n")])
      plannedTest run `shouldSatisfy` T.isInfixOf "dpm build --all && dfr_failed=0 && { echo '[dfreview] dpm test in ./main'; (cd './main' && dpm test) || dfr_failed=1; }"
      plannedTest run `shouldSatisfy` T.isSuffixOf "[ \"$dfr_failed\" = 0 ]"

    it "builds and tests a Cabal project in a run of its own, between the Daml project and the JVM build of the same root, or in its folder" $ do
      let runs = planned [("Cargo.toml", "[package]\n"), ("daml.yaml", ""), ("ledger.cabal", ""), ("pom.xml", "")]
      map plannedCommand runs `shouldBe` ["cargo test", "dpm build && dpm test", "cabal build all; cabal test all", "mvn test"]
      [own] <- pure (planned [("cabal.project", "packages: .\n")])
      plannedRepo own `shouldBe` "example/repo at 0123456789abcdef0123456789abcdef01234567 (Cabal)"
      plannedSources own `shouldBe` ["source", "cabal"]
      plannedPackages own `shouldBe` inRepository <> "export CABAL_CONFIG=/w/cabal.config CABAL_DIR=/w/home/.cabal && cabal build all --enable-tests --keep-going --only-dependencies"
      map (T.null . plannedPackages) runs `shouldBe` [True, True, False, True]
      [run] <- pure (listed [] [("ledger/ledger.cabal", "")])
      plannedPackages run `shouldSatisfy` T.isInfixOf " && cd 'ledger' && cabal build all "
      plannedTest run `shouldSatisfy` T.isInfixOf " && cd 'ledger' && { cabal build all "

    it "tells Maven about the proxy through its settings file" $ do
      [run] <- pure (planned [("pom.xml", "<project><maven.compiler.release>21</maven.compiler.release></project>")])
      plannedFetch run `shouldSatisfy` T.isInfixOf "<host>$proxy_host</host><port>$proxy_port</port>"
      plannedFetch run `shouldSatisfy` T.isInfixOf "mvn -B -ntp test dependency:resolve-plugins"
      plannedTest run `shouldSatisfy` T.isSuffixOf "export JAVA_HOME=/opt/toolchains/jdk21 PATH=/opt/toolchains/jdk21/bin:$PATH && mvn -B -ntp -o test"

    it "gives sbt three quarters of the container's memory in both phases" $ do
      [run] <- pure (planned [("build.sbt", "name := \"x\"\n")])
      let memory = "export JAVA_OPTS='-XX:MaxRAMPercentage=75 -Xss4M' && "
      plannedFetch run `shouldSatisfy` T.isInfixOf memory
      plannedFetch run `shouldSatisfy` T.isSuffixOf " && sbt -batch -no-colors Test/compile"
      plannedTest run `shouldBe` inRepository <> memory <> "sbt -batch -no-colors test"

    it "runs Maven on the newest Java its pom.xml names, the version its enforcer requires included, as a range or alone" $
      forM_ ["[21,)", "21"] $ \required -> do
        [run] <- pure (planned [("pom.xml", "<project><maven.compiler.release>17</maven.compiler.release>\n<requireJavaVersion>\n  <version>" <> required <> "</version>\n</requireJavaVersion></project>")])
        plannedTest run `shouldSatisfy` T.isInfixOf "JAVA_HOME=/opt/toolchains/jdk21"

    it "has Gradle take a Java of the image and download none, and print a failed test's exception in full" $ do
      [run] <- pure (planned [("build.gradle", "plugins { id 'java' }\n")])
      plannedFetch run
        `shouldSatisfy` T.isInfixOf "printf '%s\\n' 'org.gradle.java.installations.paths=/opt/toolchains/jdk17,/opt/toolchains/jdk21,/opt/toolchains/jdk25' 'org.gradle.java.installations.auto-download=false' > /w/gradle/gradle.properties"
      plannedFetch run `shouldSatisfy` T.isInfixOf "testLogging.exceptionFormat = \"full\" } }' > /w/gradle/init.d/dfreview.gradle"

    it "runs one project of a folder in that folder, with the folder's held files moved aside as the root's are, and apart from the folder's Daml package" $ do
      [run] <- pure (listed [] [("services/api/go.mod", "module x\n\ngo 1.26\n")])
      plannedRepo run `shouldBe` "example/repo at 0123456789abcdef0123456789abcdef01234567 (services/api)"
      plannedFetch run `shouldSatisfy` T.isInfixOf " && for f in 'services/.cargo/config' 'services/.cargo/config.toml' 'services/.npmrc' "
      plannedFetch run `shouldSatisfy` T.isInfixOf " && for f in 'services/api/.cargo/config' 'services/api/.cargo/config.toml' 'services/api/.npmrc' "
      plannedFetch run `shouldSatisfy` T.isSuffixOf " && cd 'services/api' && go mod download"
      plannedTest run `shouldSatisfy` T.isSuffixOf " && cd 'services/api' && export GOFLAGS='-mod=mod -timeout=0' GOPROXY=off GOSUMDB=off && go test -v ./..."
      map plannedCommand (listed [] [("a/daml.yaml", ""), ("a/pom.xml", ""), ("b/go.mod", "module x\n"), ("b/pom.xml", "")]) `shouldBe` ["dpm build --all && dpm test", "mvn test", "go test"]

    it "builds the Daml packages of folders beside a build in the root, and then no other project of a folder" $
      map plannedCommand (listed [] [("Cargo.toml", "[package]\n"), ("a/daml.yaml", ""), ("b/go.mod", "module x\n")]) `shouldBe` ["cargo test", "dpm build --all && dpm test"]

    it "gives a repository with two builds two runs with different ids" $ do
      let runs = planned [("Cargo.toml", "[package]\n"), ("daml.yaml", "sdk-version: 3.6.3\n")]
          different ids = length ids == 2 && take 1 ids /= drop 1 ids
      map plannedCommand runs `shouldBe` ["cargo test", "dpm build && dpm test"]
      map plannedId runs `shouldSatisfy` different
      map plannedId (listed [] [("Daml/daml.yaml", ""), ("Daml/go.mod", "module x\n")]) `shouldSatisfy` different

  describe "ownLine" $
    it "prints the words after the review's own mark" $
      ownLine "setup done" `shouldBe` "echo '[dfreview] setup done'"

  describe "writeLines" $
    it "writes each line to the file as it stands, one with a quote too" $
      writeLines "/w/notes" ["two words", "it's"] `shouldBe` "printf '%s\\n' 'two words' 'it'\\''s' > /w/notes"

  describe "withShims" $
    it "makes the folder before the commands that put programs there, and puts it first on the PATH after them" $
      withShims ["chmod +x /w/shims/tool"] `shouldBe` ["mkdir -p /w/shims", "chmod +x /w/shims/tool", "export PATH=/w/shims:$PATH"]

  describe "damlPlan" $ do
    it "builds the packages of a multi-package.yaml in the step before their tests, and again with them for what that step left undone, and a single package with its tests alone" $ do
      let builds = (\plan -> (langPackages plan, take 1 (langTest plan))) . damlPlan ["3.6.3"] . filesWith
      builds [("daml.yaml", "")] `shouldBe` ([], ["dpm build"])
      builds [("multi-package.yaml", "packages:\n  - ./main\n"), ("main/daml.yaml", "")] `shouldBe` (["dpm build --all"], ["dpm build --all"])

    it "runs dpm install package for each package that takes a DAR from elsewhere and for no other, once the SDK is installed where dpm can write, though the image has it" $ do
      let fetches = (\plan -> (lookup "DPM_HOME" (langEnv plan), langFetch plan)) . damlPlan ["3.6.3"] . filesWith
          package folder = "(cd /w && DAML_PACKAGE='/w/src/" <> folder <> "' dpm install package)"
      fetches [("daml.yaml", "sdk-version: 3.6.3\n" <> takes [remoteDar])] `shouldBe` (Just "/w/dpm", ["dpm install 3.6.3", package "."])
      fetches [("multi-package.yaml", "packages:\n  - ./main\n  - ./model\n  - ./test\n"), ("main/daml.yaml", takes [remoteDar]), ("model/daml.yaml", ""), ("test/daml.yaml", takes [remoteDar])]
        `shouldBe` (Just "/w/dpm", ["dpm install 3.6.3", package "./main", package "./test"])

    it "lets phase 1 reach GitHub's API only when a package takes an asset of a release" $ do
      let sources dar = langSources (damlPlan ["3.6.3"] (filesWith [("daml.yaml", takes [dar])]))
      map sources ["git:github.com/example/tokens?asset=token.dar&release=v2", "git:github.com/example/tokens?release=v2&asset=token.dar", remoteDar]
        `shouldBe` [["daml", "github-api"], ["daml", "github-api"], ["daml"]]

  describe "foldersPlan" $ do
    it "builds the Daml packages of folders from a list of them that phase 2 writes, and plans nothing when the root is a Daml project or no folder holds a package" $ do
      let setupOf = fmap langSetup . foldersPlan ["3.6.3"] . filesWith
      setupOf [("tests/daml.yaml", ""), ("trading/daml.yaml", "")] `shouldBe` Just ["printf '%s\\n' 'packages:' '  - ./tests' '  - ./trading' > multi-package.yaml"]
      map setupOf [[("daml.yaml", ""), ("trading/daml.yaml", "")], [("web/package.json", "{}")]] `shouldBe` [Nothing, Nothing]

    it "fetches, with one command for each package, the DARs that the packages it builds, and those built for their DARs alone, take from elsewhere" $ do
      let files = needing ["vendor/a"] [("app/daml.yaml", takes ["../vendor/a/.daml/dist/a.dar", remoteDar, "oci://ghcr.io/example/token:1.0.0"]), ("lib/daml.yaml", ""), ("vendor/a/daml.yaml", takes [remoteDar])]
      langFetch <$> foldersPlan ["3.6.3"] files
        `shouldBe` Just ["dpm install 3.6.3", "(cd /w && DAML_PACKAGE='/w/src/./app' dpm install package)", "(cd /w && DAML_PACKAGE='/w/src/vendor/a' dpm install package)"]

    it "leaves out the packages that cannot be built, with the SDK that these pin and the DARs that only they take, and builds the others" $ do
      let planOf = foldersPlan ["3.6.3"] . needing ["vendor/a"]
          app = ("app/daml.yaml", "")
          demo = ("demo/daml.yaml", "sdk-version: 2.10.0\n" <> takes ["../build/app.dar", "../vendor/a/.daml/dist/a.dar", remoteDar])
          tests = ("demo/tests/daml.yaml", takes ["../.daml/dist/demo.dar"])
      planOf [app, demo, tests, ("pool/daml.yaml", "source: daml\n"), ("vendor/a/daml.yaml", "")] `shouldBe` planOf [app]

  describe "folderPlan" $ do
    it "plans one package with those that build the DARs it needs, whatever the other packages lack and however many they are, and nothing for a folder whose daml.yaml was not read" $ do
      let project = [("app/daml.yaml", takes ["../lib/.daml/dist/lib-1.0.0.dar"]), ("lib/daml.yaml", takes ["../model/.daml/dist/model-1.0.0.dar"]), ("model/daml.yaml", ""), ("other/daml.yaml", takes ["../lib/.daml/dist/lib-1.0.0.dar", "token.dar"])]
          planOf = folderPlan ["3.6.3"] (filesWith (project <> [(name : "/daml.yaml", "") | name <- ['a' .. 'k']]))
          listing folders = Just [T.unwords ("printf '%s\\n' 'packages:'" : ["'  - ./" <> folder <> "'" | folder <- folders]) <> " > multi-package.yaml"]
      map (fmap langSetup . planOf) ["app", "./app/../lib/", "k"] `shouldBe` [listing ["app", "lib", "model"], listing ["lib", "model"], listing ["k"]]
      (langSkip =<< planOf "other") `shouldBe` Just ("a Daml package takes other/token.dar, which the repository does not hold at the delivered commit" <> fetchWords "other/token.dar")
      planOf "app/src" `shouldBe` Nothing

    it "fetches the DARs that this package takes from elsewhere, and not those that another package takes" $
      langFetch <$> folderPlan ["3.6.3"] (filesWith [("app/daml.yaml", takes [remoteDar]), ("other/daml.yaml", takes [remoteDar])]) "app"
        `shouldBe` Just ["dpm install 3.6.3", "(cd /w && DAML_PACKAGE='/w/src/./app' dpm install package)"]

    it "builds first only the packages whose DARs this one takes, and plans no command in one that is built for its DAR alone" $ do
      let planOf = folderPlan ["3.6.3"] (needing ["vendor/a", "vendor/b"] [("app/daml.yaml", takes ["../vendor/a/.daml/dist/a.dar"]), ("other/daml.yaml", takes ["../vendor/b/.daml/dist/b.dar"]), ("vendor/a/daml.yaml", ""), ("vendor/b/daml.yaml", "")])
      langSetup <$> planOf "app" `shouldBe` Just [buildOf "vendor/a" "a.dar", "printf '%s\\n' 'packages:' '  - ./app' > multi-package.yaml"]
      (langSkip =<< planOf "./vendor/a") `shouldBe` Just "the review builds the package in vendor/a only for the packages that take its DAR"

    it "plans a command in a package of the delivery past the ten that the review tests by itself, also when one of them takes its DAR" $ do
      let names = [[name] | name <- ['a' .. 'k']]
          listing = ("daml/multi-package.yaml", T.unlines ("packages:" : ["  - ./" <> T.pack name | name <- names]))
          taker = ("daml/a/daml.yaml", takes ["../k/.daml/dist/k.dar"])
          others = [("daml/" <> name <> "/daml.yaml", "") | name <- drop 1 names]
      langSetup <$> folderPlan ["3.6.3"] (needing ["daml/k"] (listing : taker : others)) "daml/k"
        `shouldBe` Just ["printf '%s\\n' 'packages:' '  - ./daml/k' > multi-package.yaml"]

  describe "a run the model asked for" $ do
    let asked files template args = planQueued versions ["3.6.3"] target (filesWith files) (queued template args)
        -- all runs of a review of one cargo repository: its own run, then the ones asked for
        allRuns = planAll limits versions [] (const (Just (filesWith [("Cargo.toml", "[package]\n")]))) . planWith [target] []

    it "clones and downloads like the repository's own run, then runs the template's command in the repository" $
      case asked [("Cargo.toml", "[package]\n")] CargoTest ["--features", "a,b"] of
        Left refusal -> expectationFailure (show refusal)
        Right run -> do
          plannedFetch run `shouldSatisfy` T.isPrefixOf "exec 2>&1 && git init -q /w/src"
          plannedFetch run `shouldSatisfy` T.isSuffixOf "cargo generate-lockfile && cargo fetch"
          plannedTest run `shouldBe` inRepository <> "cargo test --offline --features 'a,b' -- --show-output"

    it "uses the toolchain of the template's language, whatever else the repository holds" $
      case asked [("package.json", "{}"), ("daml.yaml", "sdk-version: 3.6.3\n")] DamlTest [] of
        Left refusal -> expectationFailure (show refusal)
        Right run -> plannedTest run `shouldBe` inRepository <> "export DPM_HOME=/opt/dpm/3.6.3 PATH=/opt/dpm/3.6.3/bin:$PATH && dpm build && dpm test"

    it "builds, or builds and tests, all packages of a Daml project when a run in its root is asked for, and one package alone when a run in its folder is" $ do
      let project = [("multi-package.yaml", "packages:\n  - ./main\n  - ./test\n"), ("main/daml.yaml", "sdk-version: 3.6.3\n"), ("test/daml.yaml", "sdk-version: 3.6.3\n")]
          commands template = (\run -> (plannedCommand run, plannedTest run)) <$> asked project template []
      [own] <- pure (planned project)
      plannedCommand <$> asked [("daml.yaml", "")] DamlBuild [] `shouldBe` Right "dpm build"
      commands DamlBuild `shouldBe` Right ("dpm build --all", inRepository <> "export DPM_HOME=/opt/dpm/3.6.3 PATH=/opt/dpm/3.6.3/bin:$PATH && dpm build --all")
      commands DamlTest `shouldBe` Right (plannedCommand own, plannedTest own)
      [snd . T.breakOnEnd "$PATH && " . plannedTest <$> asked project template ["./main"] | template <- [DamlBuild, DamlTest]] `shouldBe` [Right "cd './main' && dpm build", Right "cd './main' && dpm build && dpm test"]
      let stepBefore template args = snd . T.breakOnEnd "$PATH && " . plannedPackages <$> asked (("daml.yaml", "") : project) template args
      [stepBefore DamlTest [], stepBefore DamlTest ["./main"], stepBefore DamlScript []] `shouldBe` [Right "dpm build --all", Right "", Right ""]

    it "runs a script of package.json with the project's own package manager, after its build when it has one" $ do
      let project = [("package.json", "{\"scripts\": {\"build\": \"tsc\", \"lint\": \"eslint .\"}}"), ("pnpm-lock.yaml", "")]
          commands args = (\run -> (plannedCommand run, snd (T.breakOnEnd "setup done' && " (plannedTest run)))) <$> asked project NodeScript args
      commands ["lint"] `shouldBe` Right ("corepack pnpm run 'lint'", "{ corepack pnpm run build; echo '[dfreview] the build before this script exited' $?; } && corepack pnpm run 'lint'")
      commands ["build"] `shouldBe` Right ("corepack pnpm run 'build'", "corepack pnpm run 'build'")
      commands ["e2e"] `shouldBe` Left "the repository's package.json has no script e2e"
      plannedCommand <$> asked [("package.json", "{\"scripts\": {\"lint\": \"eslint .\"}}")] NodeScript ["lint"] `shouldBe` Right "npm run 'lint'"

    it "refuses a template for a language the repository does not have" $ do
      asked [("Cargo.toml", "[package]\n")] GoTest [] `shouldBe` Left "the root of the repository has no readable go.mod at the delivered commit, and the review runs this command only there"
      asked [("Cargo.toml", "[package]\n")] NodeScript ["lint"] `shouldBe` Left "the root of the repository has no readable package.json at the delivered commit, and the review runs this command only there"

    it "refuses a run of a Daml project that the review does not run by itself, for the same reason" $
      asked [("multi-package.yaml", "packages: []\n")] DamlTest []
        `shouldBe` Left "the project's multi-package.yaml does not list its packages as plain paths inside the repository"

    it "builds, or builds and tests, a Daml package in its folder, with the SDK it pins, whether the project is in the root or not" $ do
      let package = ("main/daml.yaml", "sdk-version: 3.7.1\n")
          commands files = [(\run -> (snd (T.breakOnEnd " && " (plannedFetch run)), snd (T.breakOnEnd "$PATH && " (plannedTest run)))) <$> asked files template ["main"] | template <- [DamlBuild, DamlTest]]
      commands [package, ("multi-package.yaml", "packages:\n  - ./main\n")]
        `shouldBe` [Right ("dpm install 3.7.1", "cd 'main' && dpm build"), Right ("dpm install 3.7.1", "cd 'main' && dpm build && dpm test")]
      commands [package]
        `shouldBe` [Right ("dpm install 3.7.1", "printf '%s\\n' 'packages:' '  - ./main' > multi-package.yaml && " <> command) | command <- ["cd 'main' && dpm build", "cd 'main' && dpm build && dpm test"]]

    it "runs the scripts of a Daml package on a sandbox, in its folder with the SDK it pins or in a root that is a package itself, and in no root that only lists packages" $ do
      let project = [("multi-package.yaml", "packages:\n  - ./main\n"), ("main/daml.yaml", "sdk-version: 3.7.1\n")]
          commands files args = (\run -> (plannedCommand run, snd (T.breakOnEnd "$PATH && " (plannedTest run)))) <$> asked files DamlScript args
      commands project ["main"] `shouldBe` Right ("cd 'main' && " <> scriptsCommand, "cd 'main' && " <> scriptsRun)
      snd . T.breakOnEnd " && " . plannedFetch <$> asked project DamlScript ["main"] `shouldBe` Right "dpm install 3.7.1"
      commands [("daml.yaml", "")] [] `shouldBe` Right (scriptsCommand, scriptsRun)
      commands project [] `shouldBe` Left "the root of the repository has no readable daml.yaml of a package at the delivered commit, so a run of a package's scripts must name its folder"

    it "refuses a run in a folder of a Daml package that it cannot build, or whose daml.yaml it did not read, and one in a root with no Daml project" $ do
      let refused files = asked files DamlTest
      refused [("main/daml.yaml", "sdk-version: 2.10.0\n")] ["main"] `shouldBe` Left "the project pins Daml SDK 2.10.0, and the test environment runs SDK 3 only"
      refused [("daml/multi-package.yaml", "packages:\n  - ./main\n"), ("daml/main/daml.yaml", "")] ["daml"] `shouldBe` Left "the review read no daml.yaml in the folder daml"
      refused [("main/daml.yaml", "")] [] `shouldBe` Left "the root of the repository has no readable multi-package.yaml or daml.yaml of a package at the delivered commit, and the review runs this command only there"

    it "refuses a repository whose name is not safe on a command line" $
      planQueued versions [] target{targetRepo = "../escape"} emptyFiles (queued GoTest [])
        `shouldBe` Left "the repository or its commit is not one the test environment clones: ../escape"

    it "takes an id from a1 to a99, and refuses any other, such as a path on the test host" $ do
      let withId ident = planQueued versions [] target (filesWith [("Cargo.toml", "[package]\n")]) (queued CargoTest []){queuedId = ident}
      mapM_ (\ident -> withId ident `shouldSatisfy` isLeft) ["../../etc", "/etc", "a1/..", "", "a0", "a100"]
      withId "a99" `shouldSatisfy` isRight

    it "runs a make target with the setup of the repository's own run" $
      case asked [("Cargo.toml", "[package]\n"), ("Makefile", "demo: build\n\tcargo run\n")] MakeTarget ["demo"] of
        Left refusal -> expectationFailure (show refusal)
        Right run -> do
          plannedFetch run `shouldSatisfy` T.isSuffixOf "cargo generate-lockfile && cargo fetch"
          plannedTest run `shouldSatisfy` T.isSuffixOf "&& make 'demo'"

    it "refuses a make target that the root Makefile does not define" $
      asked [("Makefile", "build:\n\ttrue\n")] MakeTarget ["demo"]
        `shouldBe` Left "the Makefile in the repository's root has no rule for demo"

    it "runs a script in a repository with no build of its own, after the clone alone" $
      case asked [] RepoScript ["scripts/demo.sh"] of
        Left refusal -> expectationFailure (show refusal)
        Right run -> plannedTest run `shouldBe` inRepository <> "bash './scripts/demo.sh'"

    it "runs a script and a make target after the build of the Daml project in the root, and shows them alone" $ do
      let project = [("multi-package.yaml", "packages:\n  - ./main\n"), ("main/daml.yaml", "sdk-version: 3.6.3\n"), ("Makefile", "demo:\n\t./demo.sh\n")]
          sdk = chain ("export DPM_HOME=/opt/dpm/3.6.3 PATH=/opt/dpm/3.6.3/bin:$PATH" : damlShim) <> " && "
          built = "{ dpm build --all; echo '[dfreview] the build before this script exited' $?; } && "
      map
        (fmap (\run -> (plannedCommand run, plannedTest run)) . uncurry (asked project))
        [(RepoScript, ["scripts/demo.sh"]), (MakeTarget, ["demo"])]
        `shouldBe` [ Right ("bash './scripts/demo.sh'", inRepository <> sdk <> built <> "bash './scripts/demo.sh'")
                   , Right ("make 'demo'", inRepository <> sdk <> built <> "make 'demo'")
                   ]

    it "runs a script after the build of the Node project in the root, and alone when that project has no build script" $ do
      let demo scripts = snd . T.breakOnEnd "setup done' && " . plannedTest <$> asked [("package.json", "{\"scripts\": {" <> scripts <> "}}")] RepoScript ["scripts/demo.sh"]
      demo "\"build\": \"tsc\"" `shouldBe` Right "{ npm run build; echo '[dfreview] the build before this script exited' $?; } && bash './scripts/demo.sh'"
      demo "\"test\": \"vitest\"" `shouldBe` Right "bash './scripts/demo.sh'"

    it "gives a script the Daml SDK that a package in a folder or in the root pins, beside the tools of the root's own project, if any" $ do
      let node = ("package.json", "{\"scripts\": {\"daml:test\": \"./scripts/test.sh\"}}")
          pinning version = asked [node, ("daml/main/daml.yaml", "sdk-version: " <> version <> "\n")] NodeScript ["daml:test"]
          onPath home = "npm_config_nodedir=/opt/toolchains/node22 && export DPM_HOME=" <> home <> " PATH=/opt/dpm/3.6.3/bin:$PATH && "
      fmap plannedTest (pinning "3.6.3") `shouldSatisfy` either (const False) (T.isInfixOf (onPath "/opt/dpm/3.6.3"))
      fmap plannedTest (asked [("daml/main/daml.yaml", "sdk-version: 3.6.3\n")] RepoScript ["scripts/demo.sh"])
        `shouldBe` Right (inRepository <> chain ("export DPM_HOME=/opt/dpm/3.6.3 PATH=/opt/dpm/3.6.3/bin:$PATH" : damlShim <> ["bash './scripts/demo.sh'"]))
      fmap plannedTest (asked [node, ("daml.yaml", "sdk-version: 3.6.3\n")] RepoScript ["scripts/demo.sh"]) `shouldSatisfy` either (const False) (T.isInfixOf (onPath "/opt/dpm/3.6.3"))
      fmap plannedTest (pinning "3.4.9") `shouldSatisfy` either (const False) (T.isInfixOf (onPath "/w/dpm"))
      fmap plannedFetch (pinning "3.4.9") `shouldSatisfy` either (const False) (T.isSuffixOf " && { dpm install 3.4.9 || true; }")
      fmap plannedSources (pinning "3.4.9") `shouldBe` Right ["source", "npm", "daml"]
      fmap plannedTest (pinning "2.10.0") `shouldBe` fmap plannedTest (asked [node] NodeScript ["daml:test"])

    it "runs an sbt task in a repository that has an sbt build" $ do
      asked [("build.sbt", "name := \"x\"\n")] SbtTask ["run"] `shouldSatisfy` isRight
      asked [("pom.xml", "<project/>")] SbtTask ["run"] `shouldBe` Left "the root of the repository has no readable build.sbt at the delivered commit, and the review runs this command only there"

    it "tests the named packages and suites of a Cabal project in the root, and refuses a run where the review read no such project" $ do
      plannedTest <$> asked [("ledger.cabal", "")] CabalTest ["ledger:spec"]
        `shouldBe` Right (inRepository <> "export CABAL_CONFIG=/w/cabal.config CABAL_DIR=/w/home/.cabal && " <> targetsCommand "'ledger:spec'")
      asked [("stack.yaml", "")] CabalTest []
        `shouldBe` Left "the review read no cabal.project and no .cabal file in the root of the repository, and it runs this command only there"

    it "runs on the LocalNet version MainNet runs when the delivery names none, and on no LocalNet when the run asks for none" $ do
      let localnetOf run = fmap plannedLocalnet (planQueued versions [] target (filesWith [("Cargo.toml", "[package]\n")]) run)
      localnetOf (queued CargoTest []){queuedLocalnet = True} `shouldBe` Right (Just "0.9.3")
      localnetOf (queued CargoTest []) `shouldBe` Right Nothing

    it "refuses a run on LocalNet when the bot does not pin its version, and when nothing names one" $ do
      let onLocalnet known env = fmap plannedLocalnet (planQueued known [] target (filesWith (("Cargo.toml", "[package]\n") : env)) (queued CargoTest []){queuedLocalnet = True})
      onLocalnet versions [(".env", "SPLICE_VERSION=0.7.0\n")] `shouldBe` Left "the bot pins no images and compose tree for LocalNet 0.7.0"
      onLocalnet versions{versionsMainnet = ""} [] `shouldBe` Left "the test environment names no LocalNet version to run"

    it "refuses to run the scripts of a Daml package on LocalNet" $
      planQueued versions ["3.6.3"] target (filesWith [("daml.yaml", "")]) (queued DamlScript []){queuedLocalnet = True}
        `shouldBe` Left "the scripts of a Daml package run on a Canton sandbox of their own, not on LocalNet"

    it "gives a variable of the project the value of a LocalNet variable, before the command, also in the command that the comment shows" $
      case planQueued versions [] target (filesWith [("Cargo.toml", "[package]\n")]) (queued CargoTest []){queuedLocalnet = True, queuedEnv = [("LEDGER_URL", "LOCALNET_APP_PROVIDER_JSON_API_URL")]} of
        Left refusal -> expectationFailure (show refusal)
        Right run -> do
          plannedCommand run `shouldBe` "export LEDGER_URL=\"$LOCALNET_APP_PROVIDER_JSON_API_URL\" && cargo test --offline -- --show-output"
          plannedTest run `shouldSatisfy` T.isSuffixOf (" && " <> plannedCommand run)

    it "sets no variable for a run with no LocalNet" $
      planQueued versions [] target (filesWith [("Cargo.toml", "[package]\n")]) (queued CargoTest []){queuedEnv = [("LEDGER_URL", "LOCALNET_SCAN_URL")]}
        `shouldBe` Left "only a run on LocalNet sets variables"

    it "is not started, and says why, when the host cannot plan it, and names the commit only of a delivered repository" $ do
      let runs = allRuns [queued GoTest [], (queued CargoTest []){queuedRepo = "other/repo"}]
      map plannedSkip runs
        `shouldBe` [Nothing, Just "the root of the repository has no readable go.mod at the delivered commit, and the review runs this command only there", Just "the review knows no delivered commit of this repository"]
      map plannedSha runs `shouldBe` [targetSha target, targetSha target, ""]

    it "names its command when it is not started, and none when its template refuses its arguments" $
      map plannedCommand (planAll limits versions [] (const (Just emptyFiles)) (planWith [target] [] [queued GoTest [], queued CargoTest ["--no-such-flag"]]))
        `shouldBe` ["go test -v ./...", ""]

    it "is not started, and says why, when the build files of its repository could not be read" $
      map plannedSkip (planAll limits versions [] (const Nothing) (planWith [target] [] [queued CargoTest []]))
        `shouldBe` [Just "the build files of the repository could not be read"]

    it "is not started, and says why, past the limit of runs" $ do
      let runs = allRuns (replicate 5 (queued CargoTest []))
      map plannedSkip (drop 1 runs) `shouldBe` replicate 4 Nothing <> [Just "at most 4 runs per review"]

    it "says first that the review knows no delivered commit of a run's repository, even past the limit of runs" $ do
      let runs = allRuns (replicate 4 (queued CargoTest []) <> [(queued CargoTest []){queuedRepo = "other/repo"}])
      map plannedSkip (drop 1 runs) `shouldBe` replicate 4 Nothing <> [Just "the review knows no delivered commit of this repository"]

  describe "withDaml" $ do
    it "adds the Daml SDK that the packages of a repository pin, or the image's when they pin none, and a daml for its scripts, that daml alone when the plan has an SDK, and nothing when there is no package or no SDK in the image, or when a package pins one that the review does not run" $ do
      let pinning pins = filesWith [("daml/" <> folder <> "/daml.yaml", "sdk-version: " <> pin <> "\n") | (folder, pin) <- zip ["main", "test"] pins]
          added pins = withDaml ["3.6.3"] (pinning pins) emptyPlan
          onPath home = "export DPM_HOME=" <> home <> " PATH=/opt/dpm/3.6.3/bin:$PATH"
          hasSdk = emptyPlan{langEnv = [("DPM_HOME", "/w/dpm")], langSetup = ["echo ready"]}
      added ["3.6.3"] `shouldBe` emptyPlan{langFetch = [onPath "/opt/dpm/3.6.3"], langSetup = onPath "/opt/dpm/3.6.3" : damlShim}
      added ["3.4.9"] `shouldBe` emptyPlan{langSources = ["daml"], langFetch = [onPath "/w/dpm", "{ dpm install 3.4.9 || true; }"], langSetup = onPath "/w/dpm" : damlShim}
      langSetup (withDaml ["3.6.3"] (filesWith [("daml/daml.yaml", "name: demo\n")]) emptyPlan) `shouldBe` "export DPM_HOME=/opt/dpm/3.6.3 DPM_SDK_VERSION=3.6.3 PATH=/opt/dpm/3.6.3/bin:$PATH" : damlShim
      map added [["2.10.0"], ["3.6.3;x"], ["3.6.3", "2.10.0"]] `shouldBe` [emptyPlan, emptyPlan, emptyPlan]
      map (\pin -> withDaml ["3.6.3"] (pinning [pin]) hasSdk) ["3.4.9", "2.10.0"] `shouldBe` [hasSdk{langSetup = damlShim <> ["echo ready"]}, hasSdk]
      [withDaml ["3.6.3"] emptyFiles emptyPlan, withDaml [] (pinning ["3.6.3"]) emptyPlan] `shouldBe` [emptyPlan, emptyPlan]

    it "fetches for a script the DARs that a package takes from elsewhere, and goes on when it cannot" $
      drop 1 (langFetch (withDaml ["3.6.3"] (filesWith [("daml/daml.yaml", takes [remoteDar]), ("test/daml.yaml", "")]) emptyPlan))
        `shouldBe` ["{ dpm install 3.6.3 || true; }", "{ (cd /w && DAML_PACKAGE='/w/src/daml' dpm install package) || true; }"]

  describe "scriptRun" $
    it "gives a script as the comment shows it and as it runs, after the build when the project has one, and none for a script that package.json does not have" $ do
      let project = filesWith [("package.json", "{\"scripts\": {\"build\": \"tsc\", \"lint\": \"eslint .\"}}")]
      scriptRun project emptyPlan "lint" `shouldBe` Just ("npm run 'lint'", "npm run 'lint'")
      map (scriptRun project emptyPlan{langBuild = "npm run build"}) ["lint", "build", "e2e"]
        `shouldBe` [ Just ("npm run 'lint'", "{ npm run build; echo '[dfreview] the build before this script exited' $?; } && npm run 'lint'")
                   , Just ("npm run 'build'", "npm run 'build'")
                   , Nothing
                   ]

  describe "filesIn" $ do
    it "gives the root's .nvmrc or .node-version too, unless the folder has one of its own" $ do
      let web own = filesIn "web" (filesWith ([(".nvmrc", "26\n"), ("web/package.json", "{}")] <> own))
      web [] `shouldBe` filesWith [(".nvmrc", "26\n"), ("package.json", "{}")]
      web [("web/.node-version", "24\n")] `shouldBe` filesWith [(".node-version", "24\n"), ("package.json", "{}")]

    it "gives the build files of a folder by their paths in it, without those of a Daml package, of the root or of a folder whose name only starts alike, and the repository's workflows" $
      filesIn "api" (filesWith [(".github/workflows/ci.yml", "on: push\n"), ("go.mod", "module x\n"), ("api/go.mod", "module api\n"), ("api/daml.yaml", ""), ("api2/go.mod", "module api2\n")])
        `shouldBe` filesWith [(".github/workflows/ci.yml", "on: push\n"), ("go.mod", "module api\n")]

  describe "workflowsOf" $
    it "gives the .yml and .yaml files of .github/workflows, and no file of another kind there, in a folder inside it or beside it" $
      Map.keys (workflowsOf (filesWith [(path, "") | path <- [".github/dependabot.yml", ".github/workflows/README.md", ".github/workflows/ci.yml", ".github/workflows/nightly.yaml", ".github/workflows/shared/setup.yml", "Cargo.toml"]]))
        `shouldBe` [".github/workflows/ci.yml", ".github/workflows/nightly.yaml"]

  it "reads the build files of sbt and of Cabal, so that such a project gets a run of its own" $
    ["build.sbt", "cabal.project"] `shouldSatisfy` all (`elem` wantedFiles)

  describe "filesAt" $ do
    let list = "/repos/example/repo/git/trees/" <> targetSha target <> "?recursive=1"
        raw = "/example/repo/" <> targetSha target <> "/"
        answers held cutShort call = case T.stripPrefix raw (callPath call) of
          Just path -> maybe (404, Null) ((200,) . String) (lookup (T.unpack path) held)
          Nothing -> (200, object ["truncated" .= cutShort, "tree" .= [object ["path" .= path] | (path, _) <- held]])

    it "asks for the build files that GitHub's list of the repository shows and then for those of the packages that a multi-package.yaml lists, or for the files of the root alone when GitHub cut that list short" $ do
      let held = [("api/go.mod", "module api\n"), ("daml/multi-package.yaml", "packages:\n  - ./main\n"), ("daml/main/daml.yaml", "")]
      (files, paths) <- asking (answers held False) (`filesAt` target)
      files `shouldBe` Right (filesWith held){projectPaths = Just (Set.fromList (map fst held))}
      paths `shouldBe` list : map (raw <>) ["daml/multi-package.yaml", "api/go.mod", "daml/main/daml.yaml"]
      (rootFiles, asked) <- asking (answers held True) (`filesAt` target)
      rootFiles `shouldBe` Right emptyFiles
      asked `shouldBe` list : map ((raw <>) . T.pack) wantedFiles

    it "asks for the packages in the folders when the daml.yaml of the root only pins the SDK, and leaves that one out" $ do
      let app = ("app/daml.yaml", "name: app\n")
      (files, _) <- asking (answers [("daml.yaml", "sdk-version: 3.6.3\n"), app] False) (`filesAt` target)
      files `shouldBe` Right (needing [] [app])

    it "asks last, step by step, for the daml.yaml of the packages whose DARs the others take" $ do
      let held = [("app/daml.yaml", takes ["../vendor/b/.daml/dist/b.dar"]), ("vendor/a/daml.yaml", ""), ("vendor/b/daml.yaml", takes ["../a/.daml/dist/a.dar"])]
      (files, paths) <- asking (answers held False) (`filesAt` target)
      files `shouldBe` Right (needing ["vendor/b", "vendor/a"] held)
      paths `shouldBe` list : map (raw <>) ["app/daml.yaml", "vendor/b/daml.yaml", "vendor/a/daml.yaml"]

    it "asks only once for the daml.yaml of a package past the ten whose DAR one of them takes" $ do
      let names = ['a' .. 'k']
          listing = T.unlines ("packages:" : ["  - ./" <> T.singleton name | name <- names])
          taker = ("daml/a/daml.yaml", takes ["../k/.daml/dist/k.dar"])
          held = ("daml/multi-package.yaml", listing) : taker : [("daml/" <> [name] <> "/daml.yaml", "") | name <- drop 1 names]
      (files, paths) <- asking (answers held False) (`filesAt` target)
      files `shouldBe` Right (needing ["daml/k"] held)
      paths `shouldBe` list : map ((raw <>) . T.pack . fst) held

  it "reads at most ten Daml packages of folders when the root holds none, a folder's multi-package.yaml for the packages it lists, and none of other people's code, of a template or of a folder whose name is not safe on a command line" $ do
    folderFiles (Set.fromList ["README.md", "daml/multi-package.yaml", "daml/main/daml.yaml", "daml/scratch/daml.yaml", "examples/pool/daml.yaml", "vendor/splice/daml.yaml", "templates/app/daml.yaml", ".daml/x/daml.yaml"])
      `shouldBe` ["daml/multi-package.yaml", "examples/pool/daml.yaml"]
    folderFiles (Set.fromList ["-x/daml.yaml", "my pool/daml.yaml", "b\246rse/daml.yaml", "$(id)/daml.yaml"]) `shouldBe` []
    folderFiles (Set.fromList ["daml.yaml", "examples/pool/daml.yaml"]) `shouldBe` []
    let package name = name : "/daml.yaml"
    folderFiles (Set.fromList (map package ['a' .. 'k'])) `shouldBe` map package ['a' .. 'j']

  it "reads at most three other projects of folders when the root holds no build, the fewest path parts first, none inside another and no Node project without its lock file" $ do
    let paths = Set.fromList ["README.md", "api/go.mod", "api/sub/go.mod", "api2/site/package.json", "api2/site/yarn.lock", "api2/site/.yarnrc.yml", "api2/site/.node-version", "lib/package.json", "tools/cli/Cargo.toml", "web/.nvmrc", "web/package.json", "web/package-lock.json"]
    projectFolders paths `shouldBe` ["api", "web", "api2/site"]
    folderFiles paths `shouldBe` ["api/go.mod", "web/package.json", "web/package-lock.json", "web/.nvmrc", "api2/site/package.json", "api2/site/yarn.lock", "api2/site/.yarnrc.yml", "api2/site/.node-version"]
    [projectFolders (Set.insert root paths) | root <- ["package.json", "pyproject.toml", "daml.yaml", "ledger.cabal"]] `shouldBe` [[], [], [], []]

  it "reads at most ten workflows of a repository whose root, or a folder that the review takes, holds a Cargo.toml, and none of any other" $ do
    let workflow name = ".github/workflows/" <> name
        workflows = [workflow (name : ".yml") | name <- ['a' .. 'k']]
    folderFiles (Set.fromList ("Cargo.toml" : workflows)) `shouldBe` take 10 workflows
    folderFiles (Set.fromList ["cli/Cargo.toml", workflow "ci.yaml"]) `shouldBe` ["cli/Cargo.toml", workflow "ci.yaml"]
    folderFiles (Set.fromList ["package.json", "cli/Cargo.toml", workflow "ci.yml"]) `shouldBe` []

  it "takes a folder with a cabal.project or a package's .cabal file for a Cabal project when the root holds none, and reads these files, the root's too" $ do
    let found root = (projectFolders paths, folderFiles paths, foldersNotBuilt [] paths)
          where
            paths = Set.fromList (root <> ["ledger/cabal.project", "ledger/core/core.cabal", "node/node.cabal", "tools/package.yaml", "tools/stack.yaml"])
    found [] `shouldBe` (["ledger", "node"], ["ledger/cabal.project", "node/node.cabal"], [])
    found ["app.cabal"] `shouldBe` ([], ["app.cabal"], [])
    found ["cabal.project"] `shouldBe` ([], [], [])
    found ["package.json"] `shouldBe` ([], [], ["ledger", "node"])

  describe "damlInRoot" $
    it "sees a Daml package or project in the root, and none that is only in a folder" $
      [damlInRoot (filesWith [(path, "")]) | path <- ["daml.yaml", "multi-package.yaml", "daml/daml.yaml"]] `shouldBe` [True, True, False]

  describe "cabalInRoot" $
    it "sees a Cabal project or a package's .cabal file in the root, and none that is only in a folder or has only the files of Stack" $
      [cabalInRoot (filesWith [(path, "")]) | path <- ["cabal.project", "ledger.cabal", "ledger/ledger.cabal", "stack.yaml"]] `shouldBe` [True, True, False, False]

  describe "foldersNotBuilt" $ do
    it "gives each folder once whose Daml package or other project the review does not build and test by itself, and none of the same kind as the root, whose own build may take it in, but for a Go module and a Node project with a lock file" $ do
      let left built = foldersNotBuilt built . Set.fromList
      left ["app"] ["app/daml.yaml", "api/go.mod"] `shouldBe` []
      left ["app"] ["app/daml.yaml", "lib/daml.yaml", "lib/go.mod", "a/go.mod", "b/go.mod", "c/go.mod", "d/go.mod"] `shouldBe` ["lib", "d"]
      left [] ["go.mod", "package.json", "api/go.mod", "cli/Cargo.toml", "web/package.json", "web/yarn.lock"] `shouldBe` ["api", "cli", "web"]
      left [] ["pom.xml", "build.gradle.kts", "app/build.gradle", "core/pom.xml"] `shouldBe` []

    it "leaves out the folders in src/test, which hold what the tests of another project build, and no other folder in one named src or test" $
      foldersNotBuilt [] (Set.fromList ["pom.xml", "src/test/daml/dep/daml.yaml", "app/src/test/cli/Cargo.toml", "test/e2e/go.mod", "app/src/main/daml.yaml"])
        `shouldBe` ["app/src/main", "test/e2e"]

  describe "insideRepository" $
    it "takes a plain path inside the repository, and none that is empty or absolute, steps back up or holds a character that is not safe on a command line" $ do
      filter (not . insideRepository) ["main", "./main", "daml/trading-app_2"] `shouldBe` []
      filter insideRepository ["", "/main", "main/../../elsewhere", "my pool", "b\246rse", "$(id)"] `shouldBe` []

  describe "holds" $
    it "takes the folder itself and what is inside it, and not a folder whose name only starts alike" $
      map (holds "api") ["api", "api/sub/go.mod", "api2/go.mod"] `shouldBe` [True, True, False]

  it "says why it runs nothing of a repository, calling it the repository: a name it does not clone, nothing it builds, folders GitHub did not list, or runs past the limit, though a run of it was asked for and refused" $ do
    let kinds = " project that the review builds by itself, of Node, Rust, Python, Go, Daml, Maven, Gradle, sbt or Cabal"
        goFiles = filesWith [("go.mod", "module x\n")]
    unbuilt limits [] [] target emptyFiles{projectPaths = Just (Set.fromList ["deno.json", "src/main.ts"])}
      `shouldBe` Just ("neither the root nor the folders of the repository hold a" <> kinds)
    unbuilt limits [] [] target emptyFiles `shouldBe` Just ("GitHub did not list the folders of the repository, and nothing found in its root is a" <> kinds)
    unbuilt limits [] (planAll limits versions [] (const (Just emptyFiles)) (planWith [target] [] [queued CargoTest []])) target emptyFiles
      `shouldBe` unbuilt limits [] [] target emptyFiles
    unbuilt limits [] (planRepo [] target{targetRepo = "example/other"} goFiles <> planRepo [] target{targetSha = "v1.2.3"} goFiles) target goFiles
      `shouldBe` Just "the review's limit of 8 runs was reached before any run of the repository"
    unbuilt limits [] [] target{targetSha = "rm -rf /"} goFiles `shouldBe` Just "the repository or its commit is not one the test environment clones"

  it "says what it leaves out of a repository that it runs some of: the folders that GitHub did not list, and the projects that get no run of its own, three of them by name" $ do
    let left files = unbuilt limits [] (planRepo [] target files) target files
        leftAfterOneRun files = unbuilt limits [] (take 1 (planRepo [] target files)) target files
        built = [("go.mod", "module x\n"), ("app/daml.yaml", "")]
        beside paths = (filesWith built){projectPaths = Just (Set.fromList (map fst built <> paths))}
        unlisted = "any other project in the folders of the repository, which GitHub did not list"
        notBuilt names = " of the repository (" <> names <> "), which the review does not build and test by itself"
        three = filesWith [("go.mod", "module x\n"), ("daml.yaml", ""), ("pom.xml", "")]
        requested = planAll limits{testPlannedRuns = 0} versions [] (const (Just three)) (planWith [target] [] [queued GoTest []])
    left (beside ["README.md"]) `shouldBe` Nothing
    left (beside ["cli/Cargo.toml"]) `shouldBe` Just ("1 project" <> notBuilt "cli")
    left (needing ["lib"] [("app/daml.yaml", takes ["../lib/.daml/dist/lib.dar"]), ("lib/daml.yaml", "")]) `shouldBe` Just ("1 project" <> notBuilt "lib")
    left (beside [name : "/Cargo.toml" | name <- ['a' .. 'e']]) `shouldBe` Just ("5 projects" <> notBuilt "a, b, c and 2 more")
    left three `shouldBe` Just unlisted
    leftAfterOneRun three `shouldBe` Just (unlisted <> "; 2 projects" <> notBuilt "Daml and Maven")
    leftAfterOneRun (beside ["cli/Cargo.toml"]) `shouldBe` Just ("2 projects" <> notBuilt "Daml packages and cli")
    unbuilt limits [] requested target three `shouldBe` Just (unlisted <> "; 3 projects" <> notBuilt "the root, Daml and Maven")

  it "says of each Daml package that it leaves out of the run of the others what it lacks, and nothing when that run itself says why none can be built" $ do
    let left files = unbuilt limits [] (planRepo [] target files) target files
        demo = ("demo/daml.yaml", takes ["../build/app.dar"])
        pool = ("pool/daml.yaml", "source: daml\n")
        notHeld = ", which the repository does not hold at the delivered commit"
    left (needing [] [("app/daml.yaml", ""), demo, pool])
      `shouldBe` Just
        ( "2 projects of the repository (demo and pool), which the review does not build and test by itself; demo takes build/app.dar"
            <> notHeld
            <> fetchWords "build/app.dar"
            <> "; pool's source is pool/daml"
            <> notHeld
        )
    -- a package in src/test is not counted among the projects left out
    left (needing [] [("app/daml.yaml", ""), ("src/test/dep/daml.yaml", "source: daml\n")]) `shouldBe` Just ("src/test/dep's source is src/test/dep/daml" <> notHeld)
    left (needing [] [demo, pool]) `shouldBe` Nothing

  it "names for each of the delivery's own runs the LocalNet version it may run once more on, or why there is none, and nothing for a requested run" $ do
    let reruns files = map plannedRerun (planAll limits versions [] (const (Just (filesWith files))) (planWith [target, target{targetRepo = "example/other"}] [] [queued CargoTest []]))
        cargo = ("Cargo.toml", "[package]\n")
        notPinned = NoRerun "the bot pins no images and compose tree for LocalNet 0.7.0"
    reruns [cargo, (".env", "SPLICE_VERSION=0.9.4\n")] `shouldBe` [Just (RerunOn "0.9.4"), Just (RerunOn "0.9.4"), Nothing]
    reruns [cargo] `shouldBe` [Just (RerunOn "0.9.3"), Just (RerunOn "0.9.3"), Nothing]
    reruns [cargo, (".env", "SPLICE_VERSION=0.7.0\n")] `shouldBe` [Just notPinned, Just notPinned, Nothing]

  it "leaves for reruns the places that the limit of runs leaves after the delivery's own runs and the runs that install the claimed versions" $ do
    let plan most = planOfTwo most [PackageVersion Npm "left-pad" "1.3.0"] [queued CargoTest []]
    [rerunPlaces limits{testPlannedRuns = most} (plan most) | most <- [8, 2, 1]] `shouldBe` [5, 0, 0]

  it "plans at most as many runs as the limits allow" $ do
    let files = filesWith [("Cargo.toml", "[package]\n")]
        targets = [target{targetRepo = "example/r" <> T.pack (show n)} | n <- [1 .. 12 :: Int]]
    length (planAll limits versions [] (const (Just files)) (planWith targets [] [])) `shouldBe` 8

  describe "the runs that install the package versions the report claims" $ do
    let installs packages = planAll limits versions [] (const Nothing) (planWith [] packages [])

    it "installs each registry's packages in one run, each at one version, after the first repository's runs and before the others', within the limit" $ do
      let claimed = [PackageVersion Npm "@acme/tool" "1.2.3", PackageVersion Crates "uuid" "1.10.0", PackageVersion Npm "uuid" "9.0.1", PackageVersion Npm "uuid" "10.0.0"]
          subjects most = map plannedRepo (planOfTwo most claimed [])
          own repo = repo <> " at " <> targetSha target
      subjects 8 `shouldBe` [own "example/repo", "npm @acme/tool@1.2.3, uuid@9.0.1", "crates.io uuid@1.10.0", own "example/other"]
      subjects 2 `shouldBe` [own "example/repo", "npm @acme/tool@1.2.3, uuid@9.0.1"]

    it "leaves out a package whose name or version is not safe on a command line, or whose name is longer than 64 characters" $ do
      let named size = PackageVersion Crates (T.replicate size "a") "1.0.0"
      installs [named 65] `shouldBe` []
      length (installs [named 64]) `shouldBe` 1
      installs (PackageVersion Crates "serde" "1.0.0; rm -rf /" : [PackageVersion Npm name "1.0.0" | name <- ["-g", "evil/repo", "@acmé/tool", "@acme/-g", "acmé"]]) `shouldBe` []

    it "leaves out an npm or Cargo version of fewer than three numbers, which they read as a range, but not a PyPI one" $
      map plannedRepo (installs [PackageVersion Npm "left-pad" "1.3", PackageVersion Crates "serde" "1.0", PackageVersion Pypi "django" "5.0"]) `shouldBe` ["PyPI django@5.0"]

    it "installs npm's versions exactly and without their scripts, then lists them offline" $ do
      [run] <- pure (installs [PackageVersion Npm "@acme/tool" "1.2.3"])
      plannedFetch run
        `shouldBe` "exec 2>&1 && mkdir -p /w/src && cd /w/src && export PATH=/opt/toolchains/node22/bin:$PATH npm_config_nodedir=/opt/toolchains/node22 && npm init -y >/dev/null && npm install --ignore-scripts --no-audit --no-fund --save-exact '@acme/tool@1.2.3'"
      plannedTest run `shouldSatisfy` T.isSuffixOf " && npm ls"
      plannedSha run `shouldBe` ""
      plannedSources run `shouldBe` ["npm"]
      plannedCommand run `shouldBe` "npm ls"

    it "builds a new crate that depends on the claimed crates, offline" $ do
      [run] <- pure (installs [PackageVersion Crates "serde" "1.0.200", PackageVersion Crates "canton-ledger" "0.1.0"])
      plannedFetch run `shouldBe` "exec 2>&1 && mkdir -p /w/src && cd /w/src && cargo init -q --vcs none --name dfreview-probe && cargo add 'serde@=1.0.200' 'canton-ledger@=0.1.0' && cargo fetch"
      plannedTest run `shouldBe` inRepository <> "cargo build --offline"
      plannedSources run `shouldBe` ["rust"]
      plannedCommand run `shouldBe` "cargo build --offline"

    it "downloads PyPI's versions as wheels, and installs them from those files alone" $ do
      [run] <- pure (installs [PackageVersion Pypi "acme-tool" "0.4.1"])
      plannedFetch run `shouldSatisfy` T.isSuffixOf " && python -m pip download --only-binary=:all: --dest /w/wheels 'acme-tool==0.4.1'"
      plannedTest run `shouldSatisfy` T.isSuffixOf " && . /w/venv/bin/activate && pip install --no-index --find-links /w/wheels 'acme-tool==0.4.1'"
      plannedSources run `shouldBe` ["python"]
      plannedCommand run `shouldBe` "pip install --no-index"

  describe "nodeMajor" $ do
    let engines range = [("engines", object ["node" .= (range :: Text)])]

    it "reads the major version of Node that the engines field names first, and gives 22 when it names no number or is not there" $
      map (nodeMajor emptyFiles) [engines ">=24.1.0", engines "^20 || ^22", engines "lts/*", []] `shouldBe` [24, 20, 22, 22]

    it "takes the version of .nvmrc, then that of .node-version, before that of the engines field, and passes over a name without a number" $ do
      let both name = [(".nvmrc", name), (".node-version", "24.21.0\n")]
      [nodeMajor (filesWith files) (engines ">=20") | files <- [both "v26.14.0\n", both "lts/*\n", [(".nvmrc", "lts/*\n")]]]
        `shouldBe` [26, 24, 20]

    it "takes an LTS line of Node by its name, and passes over the comments of a .nvmrc" $
      [nodeMajor (filesWith [(".nvmrc", text)]) (engines ">=20") | text <- ["lts/jod\n", "# as in CI\nlts/krypton\n", "lts/lithium\n", "\n26 # as in CI\n"]]
        `shouldBe` [22, 24, 26, 26]

  describe "nodeToolchain" $
    it "gives the oldest Node of the image that is no older than the version asked for, and the newest for a later one" $
      map (lookup "npm_config_nodedir" . nodeToolchain) [18, 22, 23, 24, 25, 26, 27]
        `shouldBe` map (Just . ("/opt/toolchains/node" <>)) ["22", "22", "24", "24", "26", "26", "26"]

  describe "npmFetch" $
    it "runs the npm command it is given without any package's scripts" $
      map npmFetch ["ci", "install"]
        `shouldBe` ["npm ci --ignore-scripts --no-audit --no-fund", "npm install --ignore-scripts --no-audit --no-fund"]

  describe "wheelPlan" $
    it "downloads the requirements as wheels outside the repository and installs them offline from those alone, with the Python of the given minor version" $ do
      let plan minor = wheelPlan minor ["acme-sdk==1.2.0", "pytest>=8"]
      langFetch (plan 13) `shouldBe` ["cd /w", "python -m pip download --only-binary=:all: --dest /w/wheels 'acme-sdk==1.2.0' 'pytest>=8'"]
      langSetup (plan 13) `shouldBe` ["python -m venv /w/venv", ". /w/venv/bin/activate", "pip install --no-index --find-links /w/wheels 'acme-sdk==1.2.0' 'pytest>=8'"]
      map (lookup "PATH" . langEnv . plan) [12, 13] `shouldBe` [Just "/opt/toolchains/python312/bin:$PATH", Just "/opt/toolchains/python313/bin:$PATH"]

  describe "reading build files" $ do
    it "reads a plain toolchain pin, old style and new" $ do
      toolchainPin "nightly-2026-01-01\n" `shouldBe` Just ToolchainPin{pinChannel = "nightly-2026-01-01", pinComponents = [], pinTargets = []}
      toolchainPin "[toolchain]\nchannel = \"1.80.0\"\ntargets = [\"wasm32-unknown-unknown\"]\nprofile = \"minimal\"\n"
        `shouldBe` Just ToolchainPin{pinChannel = "1.80.0", pinComponents = [], pinTargets = ["wasm32-unknown-unknown"]}

    it "refuses a toolchain file that points rustup at a folder of the repository" $
      toolchainPin "[toolchain]\npath = \"./my-toolchain\"\n" `shouldBe` Nothing

    it "refuses a toolchain name that could be read as an option" $
      toolchainPin "[toolchain]\nchannel = \"--help\"\n" `shouldBe` Nothing

    it "leaves addresses, options and local paths out of the requirements" $ do
      requirementLines "requests>=2\n-r other.txt\ngit+https://example.org/x.git\n./local  # a path\nnumpy # pinned later\n"
        `shouldBe` ["requests>=2", "numpy"]
      declaredRequirements (filesWith [("pyproject.toml", "[build-system]\nrequires = [\"hatchling\", \"x @ https://example.org/x.whl\"]\n")])
        `shouldBe` ["hatchling"]

isLeft :: Either a b -> Bool
isLeft = \case
  Left _ -> True
  Right _ -> False

target :: Target
target = Target{targetRepo = "example/repo", targetSha = "0123456789abcdef0123456789abcdef01234567", targetHow = "", targetGuessed = False, targetBeforeReport = True, targetAlsoNamed = []}

queued :: RunTemplate -> [Text] -> QueuedRun
queued template args = QueuedRun{queuedId = "a1", queuedRepo = "example/repo", queuedTemplate = template, queuedArgs = args, queuedLocalnet = False, queuedEnv = []}

-- | A repository of these build files, the paths of which GitHub did not list.
filesWith :: [(FilePath, Text)] -> ProjectFiles
filesWith files = emptyFiles{projectMap = Map.fromList files}

-- | A repository of these files, the paths of which GitHub listed, with these
-- folders of Daml packages read only for their DARs.
needing :: [FilePath] -> [(FilePath, Text)] -> ProjectFiles
needing needed files = (filesWith files){projectPaths = Just (Set.fromList (map fst files)), projectNeeded = needed}

-- | A @daml.yaml@ that takes these DARs.
takes :: [Text] -> Text
takes dars = T.unlines ("data-dependencies:" : ["  - " <> dar | dar <- dars])

-- | A workflow with one job, which has these steps.
workflowWith :: [Text] -> Text
workflowWith steps = T.unlines (["jobs:", "  test:", "    steps:"] <> map ("    - " <>) steps)

-- | A DAR of another git repository, as a @daml.yaml@ names it.
remoteDar :: Text
remoteDar = "git:github.com/example/tokens#v2?path=dars/token.dar"

-- | The plan of a review of two cargo repositories, which makes at most this
-- many runs by itself, for these claimed packages and requested runs.
planOfTwo :: Int -> [PackageVersion] -> [QueuedRun] -> [PlannedRun]
planOfTwo most packages requested = planAll limits{testPlannedRuns = most} versions [] (const (Just (filesWith [("Cargo.toml", "[package]\n")]))) (planWith [target, target{targetRepo = "example/other"}] packages requested)

-- | The plan of a review of these repositories, with these claimed packages
-- and requested runs.
planWith :: [Target] -> [PackageVersion] -> [QueuedRun] -> Plan
planWith targets packages requested = samplePlan{planTargets = targets, planPackages = packages, Sandbox.planQueued = requested}

-- | The limits of the test environment that the examples of a plan and of a
-- session start from.
limits :: TestLimits
limits =
  TestLimits
    { testMinutesPerReview = 60
    , testMinutesForVerdicts = 30
    , testMinutesPerStep = 15
    , testPlannedRuns = 8
    , testAgentRuns = 4
    , testContainer = ContainerLimits{containerCpus = 4, containerMemoryGiB = 8, containerPids = 4096, containerTmpGiB = 2, containerLogMiB = 50}
    , testDiskGiB = 30
    , testCpuMinutes = 240
    , testDownloadGiB = 15
    }

versions :: Versions
versions =
  Versions
    { versionsMainnet = "0.9.3"
    , versionsPinned = Map.fromList [(version, Bundle{bundleUrl = "https://example.org/bundle.tar.gz", bundleSha256 = ""}) | version <- ["0.6.11", "0.9.3", "0.9.4"]]
    }
