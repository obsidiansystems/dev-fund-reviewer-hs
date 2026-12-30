-- | The templates' commands and their refusals: an accepted cargo flag
-- list, and every argument that would start a shell construct.
module Dfreview.Sandbox.TemplatesSpec (spec) where

import Data.Text qualified as T
import Dfreview.Json (enumWord)
import Dfreview.Sandbox.Plan.Cabal (targetsCommand)
import Dfreview.Sandbox.Plan.DamlScript (scriptsCommand)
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

  it "tests all packages of a Cabal project, or the named packages and suites, and takes neither an option nor a word that the shell reads" $ do
    templateCommand CabalTest [] `shouldBe` Right (targetsCommand "all")
    templateCommand CabalTest ["ledger", "./core", "api:spec"] `shouldBe` Right (targetsCommand "'ledger' './core' 'api:spec'")
    templateCommand CabalTest ["ledger", "--dry-run"] `shouldSatisfy` isLeft
    templateCommand CabalTest ["$(id)"] `shouldSatisfy` isLeft

  it "describes every template, each in a line that starts with its name" $ do
    let described name = any (T.isPrefixOf (name <> ": ")) (T.lines describeTemplates)
    filter (not . described) (map enumWord [minBound .. maxBound :: RunTemplate]) `shouldBe` []

  it "tells the model the name of the package that provisioning uploads, and that a participant refuses another build of it" $ do
    describeTemplates `shouldSatisfy` T.isInfixOf "LOCALNET_LICENSING_PACKAGE gives its name, #quickstart-licensing."
    describeTemplates `shouldSatisfy` T.isInfixOf "KNOWN_PACKAGE_VERSION"

  it "tells the model on which participant each test party lives, and which one has no Canton Coin" $
    describeTemplates `shouldSatisfy` T.isInfixOf "Alice and Carol live on the participant of the app provider, and Bob on that of the app user. Carol has no wallet and no Canton Coin."

  describe "the templates that run a program of the delivery" $ do
    it "runs an example of a crate" $
      templateCommand CargoRun ["--example", "transfer", "--features", "demo"]
        `shouldBe` Right "cargo run --offline --example 'transfer' --features 'demo'"

    it "takes no cargo flag that the run template does not list" $ do
      templateCommand CargoRun ["--manifest-path", "/etc/x"] `shouldSatisfy` isLeft
      templateCommand CargoRun ["--example"] `shouldSatisfy` isLeft

    it "builds a Daml package without testing it" $
      templateCommand DamlBuild ["daml/app"] `shouldBe` Right "cd 'daml/app' && dpm build"

    it "runs the scripts of one Daml package, in the root or in a folder" $ do
      templateCommand DamlScript [] `shouldBe` Right scriptsCommand
      templateCommand DamlScript ["daml/app"] `shouldBe` Right ("cd 'daml/app' && " <> scriptsCommand)
      templateCommand DamlScript ["daml/app", "daml/lib"] `shouldSatisfy` isLeft

    it "runs sbt tasks and nothing that is not a task" $ do
      templateCommand SbtTask ["core/test", "run"] `shouldBe` Right "sbt -batch -no-colors 'core/test' 'run'"
      templateCommand SbtTask [] `shouldSatisfy` isLeft
      templateCommand SbtTask ["-Dsbt.override.build.repos=true"] `shouldSatisfy` isLeft

    it "runs one make target, and no option of make" $ do
      templateCommand MakeTarget ["demo"] `shouldBe` Right "make 'demo'"
      templateCommand MakeTarget ["-f", "other.mk"] `shouldSatisfy` isLeft
      templateCommand MakeTarget ["--eval=x"] `shouldSatisfy` isLeft

    it "runs a script of the repository with its arguments" $
      templateCommand RepoScript ["./scripts/demo.sh", "--parties", "2"]
        `shouldBe` Right "bash './scripts/demo.sh' '--parties' '2'"

    it "runs no script outside the repository" $ do
      templateCommand RepoScript ["../other/run.sh"] `shouldSatisfy` isLeft
      templateCommand RepoScript ["/bin/sh"] `shouldSatisfy` isLeft
      templateCommand RepoScript ["scripts/../../x.sh"] `shouldSatisfy` isLeft
      templateCommand RepoScript ["-c"] `shouldSatisfy` isLeft

  describe "inPackage" $
    it "runs a command in the root, or in the folder of the one package that is named" $ do
      inPackage [] "dpm build" `shouldBe` Right "dpm build"
      inPackage ["daml/app"] "dpm build" `shouldBe` Right "cd 'daml/app' && dpm build"
      inPackage ["daml/app", "daml/lib"] "dpm build" `shouldSatisfy` isLeft

  describe "scriptPath" $
    it "writes a path as the repository's file list does" $ do
      scriptPath "./scripts/demo.sh" `shouldBe` Just "scripts/demo.sh"
      scriptPath "scripts//demo.sh" `shouldBe` Nothing

  describe "definesTarget" $ do
    let makefile = "VERSION := 1.2\n.PHONY: demo test\nbuild:\n\tcargo build\ndemo test: build\n\t./run.sh\n"
    it "finds a rule's target, alone or among several" $ do
      definesTarget makefile "build" `shouldBe` True
      definesTarget makefile "demo" `shouldBe` True
    it "does not take an assignment or a recipe line for a rule" $ do
      definesTarget makefile "VERSION" `shouldBe` False
      definesTarget makefile "cargo" `shouldBe` False
      definesTarget makefile "install" `shouldBe` False

  describe "checkLocalnet" $
    it "refuses the scripts of a Daml package on LocalNet, and nothing else" $ do
      let refused localnet = [template | template <- [minBound .. maxBound], isLeft (checkLocalnet template localnet)]
      map refused [True, False] `shouldBe` [[DamlScript], []]

  describe "localnetExports" $ do
    it "exports a variable with the value of a variable of localnet.env" $
      localnetExports [("PARTY", "LOCALNET_ALICE_PARTY")] `shouldBe` Right ["export PARTY=\"$LOCALNET_ALICE_PARTY\""]
    it "takes no value that is not a variable of localnet.env" $ do
      localnetExports [("PARTY", "$(id)")] `shouldSatisfy` isLeft
      localnetExports [("PARTY", "HOME")] `shouldSatisfy` isLeft
    it "takes no name that is not a plain variable name, or that the run's tools depend on" $ do
      localnetExports [("a;b", "LOCALNET_ALICE_PARTY")] `shouldSatisfy` isLeft
      localnetExports [("PATH", "LOCALNET_ALICE_PARTY")] `shouldSatisfy` isLeft
      localnetExports [("LD_PRELOAD", "LOCALNET_ALICE_PARTY")] `shouldSatisfy` isLeft
    it "takes as many variables as one run sets, and no more" $ do
      let pairs n = replicate n ("PARTY", "LOCALNET_ALICE_PARTY")
      localnetExports (pairs maxVariables) `shouldSatisfy` isRight
      localnetExports (pairs (maxVariables + 1)) `shouldBe` Left "a run sets at most 12 variables"

isLeft :: Either a b -> Bool
isLeft = \case
  Left _ -> True
  Right _ -> False

isRight :: Either a b -> Bool
isRight = \case
  Right _ -> True
  Left _ -> False
