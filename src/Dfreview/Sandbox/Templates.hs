-- | The fixed commands the model may ask for. Each template is one command
-- line that takes a few checked arguments; no argument of it can start a
-- shell construct, so a run asks for what the template runs and nothing
-- else.
module Dfreview.Sandbox.Templates
  ( templateCommand
  , describeTemplates
  ) where


import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Shell (shellQuote, validArg)
import Dfreview.Types.Sandbox (RunTemplate (..))

-- | The most arguments one command line takes.
maxArgs :: Int
maxArgs = 12

-- | The command line of a template with its arguments, or one sentence with
-- why the arguments are refused.
templateCommand :: RunTemplate -> [Text] -> Either Text Text
templateCommand template args
  | length args > maxArgs = Left ("the run takes at most " <> count <> " arguments")
  | otherwise = case template of
      NodeScript -> case args of
        [script] | argOk script -> Right ("npm run " <> shellQuote script)
        _ -> Left "give exactly one script name of package.json"
      CargoTest -> cargo ("cargo test --offline") " -- --show-output"
      CargoBuild -> cargo "cargo build --offline" ""
      GoTest -> goTest
      Pytest -> pytest
      DamlTest -> daml
      MavenTest -> maven
      GradleTest -> gradle
  where
    count = T.pack (show maxArgs)
    -- One argument checked: a word of safe characters that does not start
    -- anything the shell reads, however it stands in the command.
    argOk a = validArg a && maybe False (`notElem` (";&|<>(" :: String)) (fst <$> T.uncons a)
    -- The arguments of a cargo command are its flags: --workspace,
    -- --all-features, or a flag that takes one value, which is quoted.
    cargo plain suffix = case args of
      [] -> Right (plain <> suffix)
      _ -> (<> suffix) . T.intercalate " " . (plain :) <$> go args
      where
        go :: [Text] -> Either Text [Text]
        go [] = Right []
        go (flag : rest)
          | flag `elem` ["--workspace", "--all-features", "--all", "--locked", "--offline", "--release", "--no-fail-fast", "--all-targets", "--tests"] = (flag :) <$> go rest
          | flag `elem` ["--features", "-p", "--package", "--test", "--profile", "-j"] = case rest of
              (value : more) | argOk value -> (\more' -> flag : shellQuote value : more') <$> go more
              (_value : _) -> Left ("the value of " <> flag <> " is not one the test environment runs")
              [] -> Right [flag]
          | otherwise = Left ("the flag " <> flag <> " is not one the test environment runs")
    -- The packages of a go test: ./... or folders of the repository.
    goTest
      | all argOk args = case args of
          [] -> Right "go test -v ./..."
          _ -> Right ("go test -v " <> T.unwords (map shellQuote args))
      | otherwise = Left "the packages are folders of the repository"
    -- pytest: one path, then the verbosity that frames its summary line.
    pytest = case args of
      [path] | argOk path -> Right ("python -m pytest -rs " <> shellQuote path <> " --verbosity=0")
      _ -> Left "give one test file or folder"
    -- dpm: in the root, or in one package folder of a multi-package project.
    daml = case args of
      [] -> Right "dpm build && dpm test"
      [folder] | argOk folder -> Right ("cd " <> shellQuote folder <> " && dpm build && dpm test")
      _ -> Left "give no argument, or one package folder"
    -- The build tools run offline, on the flags the report cites.
    maven
      | all argOk args = Right ("mvn -B -ntp -o " <> T.unwords (map shellQuote args))
      | otherwise = Left "the goals are words of letters, digits and _@./:+=,-"
    gradle
      | all argOk args = Right ("gradle --offline --no-daemon --console=plain " <> T.unwords (map shellQuote args))
      | otherwise = Left "the tasks are words of letters, digits and _@./:+=,-"

-- | What each template runs and which arguments it takes, for the model.
describeTemplates :: Text
describeTemplates =
  T.intercalate
    "\n"
    [ "node_script: `npm run <script>`, one script name of package.json."
    , "cargo_test: `cargo test --offline <flags> -- --show-output`; flags: --workspace, --all-features, or --features, -p, --package, --test, --profile, -j with one value."
    , "cargo_build: `cargo build --offline <flags>`; the same flags."
    , "go_test: `go test -v <packages>`; packages are folders of the repository, or none for ./...."
    , "pytest: `python -m pytest -rs <path> --verbosity=0`; one test file or folder."
    , "daml_test: `dpm build && dpm test`, in the root or in one package folder."
    , "maven_test: `mvn -B -ntp -o <goals>`; phases or goals of the build."
    , "gradle_test: `gradle --offline --no-daemon --console=plain <tasks>`; tasks of the build."
    , "Every argument is a word of letters, digits and _@./:+=,-; at most 12."
    ]
