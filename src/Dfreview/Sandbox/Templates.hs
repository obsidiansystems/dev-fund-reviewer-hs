-- | The fixed commands the model may ask for. Each template is one command
-- line that takes a few checked arguments; no argument of it can start a
-- shell construct, so a run asks for what the template runs and nothing
-- else.
--
-- Some templates build or test: they run the project's own suite. The
-- others run a program of the delivery, for the build, test and demo
-- steps a team describes: an example or binary of a Rust crate, the
-- scripts of a Daml package on a Canton sandbox, an sbt task, a target of
-- the root Makefile, or a shell script of the repository. What these run is
-- the team's own code, in the same container with no network as its tests.
module Dfreview.Sandbox.Templates
  ( templateCommand
  , inPackage
  , describeTemplates
  , scriptPath
  , definesTarget
  , checkLocalnet
  , localnetExports
  , maxVariables
  ) where

import Data.Char (isAlphaNum, isAsciiUpper, isDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, matches, regex)
import Dfreview.Sandbox.Localnet.Provision (bareAddresses, licensingPackage, localnetVariables)
import Dfreview.Sandbox.Plan.Cabal (targetsCommand)
import Dfreview.Sandbox.Plan.DamlScript (scriptsCommand)
import Dfreview.Sandbox.Shell (argOk, shellQuote)
import Dfreview.Types.Sandbox (RunTemplate (..))

-- | The most arguments one command line takes.
maxArgs :: Int
maxArgs = 12

-- | The command line of a template with its arguments, or one sentence with
-- why the arguments are refused. A script of @package.json@ runs as
-- 'Dfreview.Sandbox.Plan.Node.scriptRun' gives it, and the root of a Daml
-- project is built and tested as its own plan does. Their lines here are
-- shown only for a run that the plan refuses or that came back with no
-- record. The line of a Daml package's scripts leaves out how they wait for
-- their sandbox ('Dfreview.Sandbox.Plan.DamlScript.scriptsRun').
templateCommand :: RunTemplate -> [Text] -> Either Text Text
templateCommand template args
  | length args > maxArgs = Left ("the run takes at most " <> count <> " arguments")
  | otherwise = case template of
      NodeScript -> case args of
        [script] | argOk script -> Right ("npm run " <> shellQuote script)
        _ -> Left "give exactly one script name of package.json"
      CargoTest -> cargo testFlags testValued "cargo test --offline" " -- --show-output"
      CargoBuild -> cargo testFlags testValued "cargo build --offline" ""
      CargoRun -> cargo ["--all-features", "--locked", "--release"] ["--features", "-p", "--package", "--example", "--bin", "--profile"] "cargo run --offline" ""
      GoTest -> goTest
      Pytest -> pytest
      DamlTest -> daml "dpm build && dpm test"
      DamlBuild -> daml "dpm build"
      DamlScript -> daml scriptsCommand
      MavenTest -> maven
      GradleTest -> gradle
      SbtTask -> sbt
      CabalTest -> cabal
      MakeTarget -> make
      RepoScript -> repoScript
  where
    count = T.pack (show maxArgs)
    testFlags = ["--workspace", "--all-features", "--all", "--locked", "--offline", "--release", "--no-fail-fast", "--all-targets", "--tests"]
    testValued = ["--features", "-p", "--package", "--test", "--profile", "-j"]
    -- The arguments of a cargo command are its flags: one that stands
    -- alone, or one that takes one value, which is quoted.
    cargo :: [Text] -> [Text] -> Text -> Text -> Either Text Text
    cargo alone valued plain suffix = (<> suffix) . T.unwords . (plain :) <$> go args
      where
        go :: [Text] -> Either Text [Text]
        go [] = Right []
        go (flag : rest)
          | flag `elem` alone = (flag :) <$> go rest
          | flag `elem` valued = case rest of
              (value : more) | argOk value -> (\more' -> flag : shellQuote value : more') <$> go more
              (_value : _) -> Left ("the value of " <> flag <> " is not one the test environment runs")
              [] -> Left ("the flag " <> flag <> " takes a value")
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
    -- dpm: in the root, or in the folder of one package.
    daml = inPackage args
    -- The build tools run offline, on the flags the report cites.
    maven
      | all argOk args = Right ("mvn -B -ntp -o " <> T.unwords (map shellQuote args))
      | otherwise = Left "the goals are words of letters, digits and _@./:+=,-"
    gradle
      | all argOk args = Right ("gradle --offline --no-daemon --console=plain " <> T.unwords (map shellQuote args))
      | otherwise = Left "the tasks are words of letters, digits and _@./:+=,-"
    -- sbt: tasks such as run, core/test or Test/compile.
    sbt
      | not (null args) && all (matches sbtTask) args = Right ("sbt -batch -no-colors " <> T.unwords (map shellQuote args))
      | otherwise = Left "give one or more sbt tasks, such as run or core/test"
    -- cabal: all packages of the project, or the targets that are named.
    cabal = case args of
      [] -> Right (targetsCommand "all")
      _
        | all (matches cabalTarget) args -> Right (targetsCommand (T.unwords (map shellQuote args)))
        | otherwise -> Left "give packages or test suites of the project, such as ledger or ledger:spec, and no options"
    -- make: one target of the Makefile in the repository's root.
    make = case args of
      [target] | targetName target -> Right ("make " <> shellQuote target)
      _ -> Left "give exactly one target of the root Makefile"
    -- A shell script of the repository, then its own arguments.
    repoScript = case args of
      (path : rest)
        | Just clean <- scriptPath path
        , all argOk rest ->
            Right (T.unwords (("bash " <> shellQuote ("./" <> clean)) : map shellQuote rest))
      _ -> Left "give the path of a shell script in the repository, then its arguments"

-- | A command of a Daml package: in the root, or in the one folder that the
-- arguments name. Any other arguments are refused.
inPackage :: [Text] -> Text -> Either Text Text
inPackage args command = case args of
  [] -> Right command
  [folder] | argOk folder -> Right ("cd " <> shellQuote folder <> " && " <> command)
  _ -> Left "give no argument, or one package folder"

sbtTask :: Regex
sbtTask = regex "^[A-Za-z][A-Za-z0-9_-]*(?:/[A-Za-z][A-Za-z0-9_-]*){0,2}$"

-- | A target of Cabal: a package, by its name or its folder, a test suite, or
-- both with a colon between them. No option matches, since one such as
-- @--dry-run@ would leave the tests out and still succeed.
cabalTarget :: Regex
cabalTarget = regex "^[A-Za-z0-9.][A-Za-z0-9._/:-]*$"

-- | Whether a word can be a make target the review runs: letters, digits,
-- @_@, @.@ and @-@, not starting like an option.
targetName :: Text -> Bool
targetName target =
  not (T.null target)
    && T.length target <= 100
    && T.all (\c -> isAlphaNum c || c `elem` ("_.-" :: String)) target
    && not ("-" `T.isPrefixOf` target)

-- | The path of a script as the repository's file list writes it, without
-- a leading @./@, or 'Nothing' for a path that is absolute, leaves the
-- repository, or holds anything but safe characters.
scriptPath :: Text -> Maybe Text
scriptPath given
  | argOk clean && all partOk (T.splitOn "/" clean) = Just clean
  | otherwise = Nothing
  where
    clean = fromMaybe given (T.stripPrefix "./" given)
    partOk part = not (T.null part) && part /= "." && part /= ".." && not ("-" `T.isPrefixOf` part)

-- | Whether a Makefile has a rule for the target: a line that names it
-- before a colon. An assignment (@NAME := value@) is not a rule.
definesTarget :: Text -> Text -> Bool
definesTarget makefile target = any rule (T.lines makefile)
  where
    rule line = case T.breakOn ":" line of
      (names, rest)
        | T.null rest || "\t" `T.isPrefixOf` line || "#" `T.isPrefixOf` line -> False
        | otherwise -> target `elem` T.words names && not ("=" `T.isPrefixOf` T.dropWhile (== ':') rest)

-- | Refuse LocalNet to a template that has no use for one: the scripts of a
-- Daml package run on the sandbox that their run starts.
checkLocalnet :: RunTemplate -> Bool -> Either Text ()
checkLocalnet template localnet
  | localnet && template == DamlScript =
      Left "the scripts of a Daml package run on a Canton sandbox of their own, not on LocalNet"
  | otherwise = Right ()

-- | The most variables of its own that one run sets.
maxVariables :: Int
maxVariables = 12

-- | The commands that give variables of a run's own the values of
-- LocalNet: @export LEDGER_HOST=\"$LOCALNET_APP_PROVIDER_GRPC_URL\"@. A
-- project's tests often read a node's address, a party or a token from
-- variables with names of their own. The value is always a variable of
-- @localnet.env@ and never text from the model, and the name is a plain
-- variable name that is not one the run's own tools depend on.
localnetExports :: [(Text, Text)] -> Either Text [Text]
localnetExports pairs
  | length pairs > maxVariables = Left ("a run sets at most " <> T.pack (show maxVariables) <> " variables")
  | otherwise = mapM export pairs
  where
    export (name, source)
      | not (variableName name) = Left (name <> " is not a variable name of capital letters, digits and _")
      | name `elem` ["PATH", "HOME", "IFS", "PWD", "SHELL"] || "LD_" `T.isPrefixOf` name = Left (name <> " is a variable the run's own tools depend on")
      | source `notElem` localnetVariables = Left (source <> " is not a variable of localnet.env")
      | otherwise = Right ("export " <> name <> "=\"$" <> source <> "\"")
    variableName name = case T.uncons name of
      Just (first, rest) -> isAsciiUpper first && T.length name <= 64 && T.all (\c -> isAsciiUpper c || isDigit c || c == '_') rest
      Nothing -> False

-- | What each template runs and which arguments it takes, for the model.
describeTemplates :: Text
describeTemplates =
  T.intercalate
    "\n"
    [ "node_script: one script name of package.json, run by the project's own package manager after the project's build script, when it has one."
    , "cargo_test: `cargo test --offline <flags> -- --show-output`; flags: --workspace, --all-features, or --features, -p, --package, --test, --profile, -j with one value."
    , "cargo_build: `cargo build --offline <flags>`; the same flags."
    , "cargo_run: `cargo run --offline <flags>`, an example or a binary of the crate; flags: --all-features, --release, or --example, --bin, --features, -p, --package, --profile with one value."
    , "go_test: `go test -v <packages>`; packages are folders of the repository, or none for ./...."
    , "pytest: `python -m pytest -rs <path> --verbosity=0`; one test file or folder."
    , "daml_test: `dpm build && dpm test`, in one package folder, or in the root for all packages of the project."
    , "daml_build: `dpm build`, in one package folder, or in the root for all packages of the project."
    , "daml_script: `dpm script --all`, which runs all scripts of a Daml package that take no argument, on a Canton sandbox that starts in the run's own container: a single participant without Splice, whose ledger the scripts share. In one package folder, or in the root when the root is a package itself, and with no localnet. It is for scripts that the team runs on a sandbox or a ledger: daml_test runs them in memory only."
    , "maven_test: `mvn -B -ntp -o <goals>`; phases or goals of the build."
    , "gradle_test: `gradle --offline --no-daemon --console=plain <tasks>`; tasks of the build."
    , "sbt_task: `sbt -batch -no-colors <tasks>`; tasks such as test, run or core/test."
    , "cabal_test: `cabal test <targets>` after a build of the same targets; targets are packages or test suites of the project, or none for all."
    , "make_target: `make <target>`; one target that the Makefile in the repository's root defines, run after the build of a Node or a Daml project in the root."
    , "repo_script: `bash <script> <arguments>`; the path of a shell script that is in the repository, then its own arguments, run after the same build."
    , "cargo_run, daml_script, sbt_task, make_target and repo_script are for the other build, test and demo steps the team describes: ask for what the report or the repository's documentation tells a reader to run."
    , "Every argument is a word of letters, digits and _@./:+=,-; at most 12. A run has no Docker, and no network or only the review's LocalNet."
    , "step: for a run with arguments, the one line of the report, another comment of the team's, the proposal or a file of the repository that tells a reader to run it, with a name of its tool, for a shell script its path, and each argument as words of that line: the JSON of a REPORT_TEXT claim, a SPEC_TEXT claim on the proposal or a TEXT_AT_REF claim, with start_line and end_line the same. Lines that a backslash joins into one command are read as one line, so any of them will do. A path in a Daml package's folder, such as that of its DAR, names the folder. A run without arguments needs none."
    , "localnet: true runs the command on a Splice LocalNet started for this review and shared by all its runs on LocalNet, with three participants, Scan, and test parties that hold Canton Coin. Its endpoints are on localhost and *.localhost as LocalNet documents them, and the variables of localnet.env are set."
    , "LocalNet has no identity provider, but LOCALNET_TOKEN_URL answers a request with client credentials with the token of its admin user. A run with that token shows how the code asks for one, not a login at a provider."
    , "Alice and Carol live on the participant of the app provider, and Bob on that of the app user. Carol has no wallet and no Canton Coin. The token and the user of each go with the addresses of that participant, and so does the party when a command acts as it, since another one refuses them. LOCALNET_ADMIN_TOKEN, whose user is LOCALNET_CLIENT_ID, works on every participant."
    , "The participants of the app provider and the app user have one package beside LocalNet's own, the licensing package of cn-quickstart. LOCALNET_LICENSING_PACKAGE gives its name, "
        <> licensingPackage
        <> ". The project's own test or script must upload any other DAR it needs, with LOCALNET_ADMIN_TOKEN. A participant refuses a second package of the same name and version, so a step that uploads the project's own build of the licensing package can fail there (KNOWN_PACKAGE_VERSION), which says nothing about the delivery."
    , "env: for a run on LocalNet, NAME=VARIABLE pairs separated by spaces, which give a variable the project's code reads the value of a variable of localnet.env, for example LEDGER_URL=LOCALNET_APP_PROVIDER_JSON_API_URL. The variables: "
        <> T.intercalate ", " localnetVariables
        <> ". Of these, "
        <> T.intercalate " and " bareAddresses
        <> " hold a host and a port without http://, which many clients refuse, and the other addresses begin with it"
        <> ". LOCALNET_SYNCHRONIZER_ID is the synchronizer's logical id (name::fingerprint), not the physical one that Canton's admin API wants: leave a variable for that one out."
    ]
