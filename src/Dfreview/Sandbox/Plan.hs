-- | The plan of a review's runs.
--
-- Each run is a shell command for each of its containers. Phase 1 clones the
-- delivered commit, or makes an empty project for the package versions the
-- delivery report claims, and downloads dependencies through the session's
-- proxy. Phase 2 builds and tests with no network. A step between them, with no
-- network either, builds the packages that phase 1 downloaded or the project's
-- own, where the language's planner asks for it. This module writes these
-- commands, from three kinds of pieces:
--
-- * the clone, which is the same for every run of a repository;
-- * a 'LangPlan' from the planner of the repository's language
--   ("Dfreview.Sandbox.Plan.Common"), or of the registry
--   ("Dfreview.Sandbox.Plan.Packages"), which says what to download and
--   how to build and test;
-- * for a run the model asked for, the command of its template
--   ("Dfreview.Sandbox.Templates"), a script of @package.json@ as
--   "Dfreview.Sandbox.Plan.Node" runs it, or the scripts of a Daml package
--   as "Dfreview.Sandbox.Plan.DamlScript" does, in place of the project's
--   own test.
--
-- Nothing in a command is taken from text that a grantee or the model
-- wrote, except through checks that allow only safe characters
-- ("Dfreview.Sandbox.Shell").
module Dfreview.Sandbox.Plan
  ( planAll
  , rerunPlaces
  , planRepo
  , unbuilt
  , cloneable
  , planQueued
  , cloneCommand
  , heldFiles
  , fetchCommand
  , testCommand
  ) where

import Data.Either (fromRight)
import Data.List (find, (\\))
import Data.Maybe (isNothing, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config.Limits (TestLimits (..))
import Dfreview.Sandbox.Localnet (Versions, versionToRun)
import Dfreview.Sandbox.Plan.Cabal (cabalPlan)
import Dfreview.Sandbox.Plan.Common (LangPlan (..), afterBuild, chain, emptyPlan, exports)
import Dfreview.Sandbox.Plan.Daml (damlPlan, folderPlan, foldersPlan, withDaml)
import Dfreview.Sandbox.Plan.DamlPackages (packageFolders, unbuildable)
import Dfreview.Sandbox.Plan.DamlScript (scriptsRun)
import Dfreview.Sandbox.Plan.Go (goPlan)
import Dfreview.Sandbox.Plan.Jvm (gradlePlan, mavenPlan, sbtPlan)
import Dfreview.Sandbox.Plan.Node (nodePlan, scriptRun)
import Dfreview.Sandbox.Plan.Packages (packagePlans)
import Dfreview.Sandbox.Plan.Python (pythonPlan)
import Dfreview.Sandbox.Plan.Rust (rustPlan)
import Dfreview.Sandbox.Project (ProjectFiles (..), cabalInRoot, damlInRoot, filesIn, filesOf, foldersNotBuilt, hasFile, projectFolders)
import Dfreview.Sandbox.Shell (shellQuote, validRef, validRepo, validSha)
import Dfreview.Sandbox.Templates (checkLocalnet, definesTarget, inPackage, localnetExports, templateCommand)
import Dfreview.Text (more, plural, upTo)
import Dfreview.Types.Claim (PackageVersion)
import Dfreview.Types.Milestone (Target (..))
import Dfreview.Types.Sandbox (Plan (planPackages, planTargets), PlannedRun (..), QueuedRun (..), Rerun (..), RunTemplate (..), ownIdOf, queuedIdOf, subjectOf)
import Dfreview.Types.Sandbox qualified as Sandbox
import System.FilePath (splitDirectories, (</>))

-- | Configuration files that a repository may contain and that tell a
-- package manager where to download from, or make it run code of the
-- repository. Phase 1 moves them aside, so that downloads go only where
-- the plan sends them and no code of the repository runs while the network
-- is reachable. Phase 2 puts them back. Of an @.npmrc@ the install gets its
-- layout settings ("Dfreview.Sandbox.Plan.Node").
heldFiles :: [Text]
heldFiles =
  [ ".cargo/config"
  , ".cargo/config.toml"
  , ".npmrc"
  , ".yarnrc"
  , ".yarnrc.yml"
  , ".pnpmfile.cjs"
  , "pip.conf"
  , ".pip/pip.conf"
  , ".pypirc"
  ]

-- | The start of phase 1: fetch exactly the delivered commit or tag into
-- @\/w\/src@, print the commit that was checked out, and move the
-- 'heldFiles' aside. It leaves the shell in @\/w\/src@.
cloneCommand :: Text -> Text -> Text
cloneCommand repo ref = chain (["exec 2>&1"] <> fetchRef <> [holdIn ""])
  where
    url = shellQuote ("https://github.com/" <> repo <> ".git")
    fetchRef
      | validSha ref =
          [ "git init -q /w/src"
          , "cd /w/src"
          , "git remote add origin " <> url
          , "git fetch -q --depth 1 origin " <> shellQuote ref
          , "echo \"SHA=$(git rev-parse FETCH_HEAD)\""
          , "git checkout -q FETCH_HEAD"
          ]
      | otherwise =
          [ "git clone -q --no-checkout --depth 1 --branch " <> shellQuote ref <> " " <> url <> " /w/src"
          , "cd /w/src"
          , "echo \"SHA=$(git rev-parse HEAD)\""
          , "git checkout -q HEAD"
          ]

-- | Move the 'heldFiles' of a folder aside to the same path under
-- @\/w\/held@. The root is the folder with an empty path.
holdIn :: FilePath -> Text
holdIn folder =
  "for f in "
    <> T.unwords [shellQuote (T.pack (folder </> T.unpack file)) | file <- heldFiles]
    <> "; do if [ -e \"$f\" ]; then mkdir -p \"/w/held/$(dirname \"$f\")\" && mv \"$f\" \"/w/held/$f\"; fi; done"

-- | The start of phase 1 of a run that clones nothing: an empty
-- @\/w\/src@. It leaves the shell there, as 'cloneCommand' does.
emptyFolder :: Text
emptyFolder = chain ["exec 2>&1", "mkdir -p /w/src", "cd /w/src"]

-- | The whole command of phase 1: the clone or the empty folder, then the
-- language's toolchain and its downloads.
fetchCommand :: Text -> LangPlan -> Text
fetchCommand start plan = chain ([start] <> exports (langEnv plan) <> langFetch plan)

-- | The whole command of phase 2, or of the step before it that builds the
-- packages: go to the repository or the empty project, put the held
-- configuration files back, set up the toolchain and what phase 1 downloaded,
-- and run the given commands.
testCommand :: LangPlan -> [Text] -> Text
testCommand plan own =
  chain (["cd /w/src", "if [ -d /w/held ]; then cp -a /w/held/. /w/src/; fi"] <> exports (langEnv plan) <> langSetup plan <> own)

-- | Every build of a repository's root that the review runs, each with
-- a label that tells its run apart: the first of Node, Rust, Python and Go
-- that the root has, then Daml, then Cabal, then one JVM build.
ownPlans :: [Text] -> Target -> ProjectFiles -> [(Text, LangPlan)]
ownPlans imageSdks target files =
  take 1 (concat [node, has ["Cargo.toml"] (rustPlan files), python, has ["go.mod"] (goPlan files)])
    <> [(" (Daml)", damlPlan imageSdks files) | damlInRoot files]
    <> [(" (Cabal)", cabalPlan) | cabalInRoot files]
    <> take 1 (concat [gradle, maven, sbt])
  where
    hasAny = any (`hasFile` files)
    has paths plan = [("", plan) | hasAny paths]
    node = [("", plan) | plan <- maybeToList (nodePlan files)]
    python = has ["pyproject.toml", "setup.py"] (pythonPlan files (targetSha target))
    gradle = [(" (Gradle)", gradlePlan files) | hasAny ["build.gradle", "build.gradle.kts"]]
    maven = [(" (Maven)", mavenPlan files) | hasAny ["pom.xml"]]
    sbt = [(" (sbt)", sbtPlan) | hasAny ["build.sbt"]]

-- | The runs the review makes of one delivered repository by itself: those
-- of its root, one of the Daml packages in its folders when its root holds
-- no Daml project, and one in each folder that
-- 'Dfreview.Sandbox.Project.projectFolders' takes, which moves that
-- folder's held files aside as well. A repository or commit whose name is
-- not safe to put on a command line gets none.
planRepo :: [Text] -> Target -> ProjectFiles -> [PlannedRun]
planRepo imageSdks target files
  | not (cloneable target) = []
  | otherwise =
      [ run{plannedId = ownIdOf "repo" (plannedRepo run), plannedMembers = langMembers plan}
      | (label, plan) <- ownPlans imageSdks target files <> daml <> folders
      , let run = plannedRun target (subjectOf target <> label) plan (langCommand plan) (langTest plan)
      ]
  where
    -- the name of a folder that is taken holds no blank, so none has this label
    daml = [(" (Daml packages)", plan) | plan <- maybeToList (foldersPlan imageSdks files)]
    folders =
      [ (" (" <> T.pack folder <> ")", inFolder folder plan)
      | folder <- maybe [] projectFolders (projectPaths files)
      , (_, plan) <- take 1 (ownPlans imageSdks target (filesIn folder files))
      ]
    -- Cargo and Yarn also read the settings of every folder above the one
    -- they run in, so the held files of each folder down to the project's
    -- go aside too.
    inFolder folder plan =
      plan
        { langFetch = map holdIn (scanl1 (</>) (splitDirectories folder)) <> [enter] <> langFetch plan
        , langSetup = enter : langSetup plan
        }
      where
        enter = "cd " <> shellQuote (T.pack folder)

-- | Why the review runs nothing of a delivered repository by itself, or what
-- it leaves out, if anything, when it runs some of it, given every run of the
-- review's plan. It adds what each 'unbuildable' package lacks. A run the
-- model asked for that the plan refused has no command for either phase, and
-- runs nothing of it. The words call it the repository: the line of its record
-- names it and its commit.
unbuilt :: TestLimits -> [Text] -> [PlannedRun] -> Target -> ProjectFiles -> Maybe Text
unbuilt limits imageSdks planned target files
  | not (cloneable target) = Just notCloned
  | any ofTarget planned = if null leftOut then Nothing else Just (T.intercalate "; " leftOut)
  | not (null own) =
      Just ("the review's limit of " <> plural (testPlannedRuns limits) "run" <> " was reached before any run of the repository")
  | unlisted = Just ("GitHub did not list the folders of the repository, and nothing found in its root is a " <> kinds)
  | otherwise = Just ("neither the root nor the folders of the repository hold a " <> kinds)
  where
    -- a planned run is named by its repository and commit, a refused one by its repository alone
    ofTarget run = plannedSha run == targetSha target && subjectOf target `T.isPrefixOf` plannedRepo run
    kinds = "project that the review builds by itself, of Node, Rust, Python, Go, Daml, Maven, Gradle, sbt or Cabal"
    own = planRepo imageSdks target files
    paths = projectPaths files
    unlisted = isNothing paths
    leftOut =
      ["any other project in the folders of the repository, which GitHub did not list" | unlisted]
        <> [plural (length names) "project" <> " of the repository (" <> upTo 3 more names <> "), which the review does not build and test by itself" | not (null names)]
        <> [T.pack package <> why | (package, why) <- lacking]
    names =
      [labelOf run | run <- own, plannedId run `notElem` map plannedId planned]
        <> map T.pack (maybe [] (foldersNotBuilt (packages \\ map fst lacking)) paths)
    packages = packageFolders files
    -- when no package can be built, the reason of their run says so
    lacking = fromRight [] (unbuildable files packages)
    -- the first run of the root has no label that tells it apart
    labelOf = maybe "the root" (T.dropEnd 1) . T.stripPrefix (subjectOf target <> " (") . plannedRepo

-- | Whether the repository and the commit have names that are safe to put on
-- a command line, so that the test environment clones them.
cloneable :: Target -> Bool
cloneable target = validRepo (targetRepo target) && validRef (targetSha target)

-- | Why the review runs nothing of a repository that is not 'cloneable'.
notCloned :: Text
notCloned = "the repository or its commit is not one the test environment clones"

-- | One run: the commands of its containers, for a language plan and the
-- commands to run as the test. A plan that says why it is not run gives a run
-- that is skipped with that reason. No test commands gives a run that only
-- downloads the dependencies.
plannedRun :: Target -> Text -> LangPlan -> Text -> [Text] -> PlannedRun
plannedRun target subject plan shown own =
  PlannedRun
    { plannedId = ""
    , plannedRepo = subject
    , plannedSha = targetSha target
    , plannedCommand = shown
    , plannedFetch = fetchCommand (cloneCommand (targetRepo target) (targetSha target)) plan
    , plannedPackages = offline (langPackages plan)
    , plannedTest = offline own
    , plannedSources = "source" : langSources plan
    , plannedLocalnet = Nothing
    , plannedRerun = Nothing
    , plannedMembers = []
    , plannedSkip = langSkip plan
    }
  where
    offline commands = if null commands then "" else testCommand plan commands

-- | The language plan that a template's command needs, or why the review
-- does not run that command in the repository.
planFor :: [Text] -> Target -> ProjectFiles -> RunTemplate -> [Text] -> Either Text LangPlan
planFor imageSdks target files template args = case template of
  NodeScript -> maybe (missing "package.json") (Right . withDaml imageSdks files) (nodePlan files)
  CargoTest -> rust
  CargoBuild -> rust
  CargoRun -> rust
  GoTest -> needs ["go.mod"] (goPlan files)
  Pytest -> needs ["pyproject.toml", "setup.py"] (pythonPlan files (targetSha target))
  DamlTest -> daml
  DamlBuild -> daml
  -- a root that only lists packages has no scripts of its own
  DamlScript
    | null args && not (hasFile "daml.yaml" files) ->
        Left (notInRoot "daml.yaml of a package" <> ", so a run of a package's scripts must name its folder")
    | otherwise -> daml
  MavenTest -> needs ["pom.xml"] (mavenPlan files)
  GradleTest -> needs ["build.gradle", "build.gradle.kts"] (gradlePlan files)
  SbtTask -> needs ["build.sbt"] sbtPlan
  CabalTest
    | cabalInRoot files -> Right cabalPlan
    | otherwise ->
        Left "the review read no cabal.project and no .cabal file in the root of the repository, and it runs this command only there"
  MakeTarget -> case (filesOf "Makefile" files, args) of
    (Nothing, _) -> missing "Makefile"
    (Just makefile, [name])
      | definesTarget makefile name -> Right repositoryPlan
      | otherwise -> Left ("the Makefile in the repository's root has no rule for " <> name)
    (Just _, _) -> Left "give exactly one target of the root Makefile"
  RepoScript -> Right repositoryPlan
  where
    rust = needs ["Cargo.toml"] (rustPlan files)
    -- With no Daml project in the root, a command in a package's folder needs
    -- that package's own daml.yaml.
    daml
      | damlInRoot files = withStep <$> unlessSkipped (damlPlan imageSdks files)
      | [folder] <- args = maybe (unread folder) unlessSkipped (folderPlan imageSdks files (T.unpack folder))
      | otherwise = missing "multi-package.yaml or daml.yaml of a package"
    -- A command of one package builds that package and what it takes, so no
    -- step before it builds all the others.
    withStep plan
      | null args && template /= DamlScript = plan
      | otherwise = plan{langPackages = []}
    unread folder = Left ("the review read no daml.yaml in the folder " <> folder)
    missing path = Left (notInRoot path <> ", and the review runs this command only there")
    notInRoot path = "the root of the repository has no readable " <> path <> " at the delivered commit"
    needs paths plan
      | any (`hasFile` files) paths = unlessSkipped plan
      | otherwise = missing (T.intercalate " or " (map T.pack paths))
    unlessSkipped plan = maybe (Right plan) Left (langSkip plan)
    -- A Makefile or a script may use any of the repository's toolchains.
    -- It gets the setup of the first run of the repository's root, or none
    -- when the review runs no build of its root, and the Daml SDK when any
    -- folder holds a Daml package.
    repositoryPlan = withDaml imageSdks files $ case [plan | (_, plan) <- ownPlans imageSdks target files, isNothing (langSkip plan)] of
      plan : _ -> plan
      [] -> emptyPlan

-- | The ids a run the model asks for may have, a1 to a99.
queuedIds :: [Text]
queuedIds = map queuedIdOf [1 .. 99]

-- | The run of one template that the model asked for. Its phase 1 is
-- that of the repository's own run in that language, with the Daml SDK that a
-- script may need ('withDaml'). Its phase 2 runs the template's command in
-- place of the project's own test: a script of @package.json@ as 'scriptRun'
-- gives it, a make target or a script of the repository 'afterBuild', the
-- scripts of a Daml package as 'scriptsRun' does, and a run in the root of a
-- Daml project with the commands of its own plan. 'Left' says why the run is
-- refused.
--
-- A run on LocalNet uses the Splice version the delivery asks for, or the
-- one MainNet runs when the delivery names none, and only one the bot pins.
-- The command that the comment shows begins with the variables that the run
-- sets, so that a reader can tell the review's settings from the delivery's.
--
-- The run's id names its folder and its log on the test host, so no id
-- but one of 'queuedIds' is taken.
planQueued :: Versions -> [Text] -> Target -> ProjectFiles -> QueuedRun -> Either Text PlannedRun
planQueued versions imageSdks target files queued
  | queuedId queued `notElem` queuedIds = Left "the run's id is not one of a1 to a99"
  | not (cloneable target) = Left (notCloned <> ": " <> targetRepo target)
  | not onLocalnet && not (null env) = Left "only a run on LocalNet sets variables"
  | otherwise = do
      command <- templateCommand template args
      checkLocalnet template onLocalnet
      plan <- planFor imageSdks target files template args
      variables <- localnetExports env
      (shown, own) <- case (template, args) of
        (NodeScript, [script]) ->
          maybe (Left ("the repository's package.json has no script " <> script)) Right (scriptRun files plan script)
        (MakeTarget, _) -> Right (command, afterBuild plan command)
        (RepoScript, _) -> Right (command, afterBuild plan command)
        -- an SDK such as 3.4.11 builds a root with several packages with --all only
        (DamlBuild, []) -> asShown (langBuild plan)
        (DamlTest, []) -> Right (langCommand plan, chain (langTest plan))
        (DamlScript, _) -> (command,) <$> inPackage args scriptsRun
        _ -> asShown command
      localnet <- if onLocalnet then Just <$> versionToRun files versions else Right Nothing
      pure
        (plannedRun target (subjectOf target) plan (chain (variables <> [shown])) (variables <> [own]))
          { plannedId = queuedId queued
          , plannedLocalnet = localnet
          }
  where
    template = queuedTemplate queued
    args = queuedArgs queued
    env = queuedEnv queued
    onLocalnet = queuedLocalnet queued
    asShown run = Right (run, run)

-- | The runs that install the package versions the delivery report claims
-- ('packagePlans'). Such a run names the registry and the versions in place
-- of a repository, and has no commit.
packageRuns :: [PackageVersion] -> [PlannedRun]
packageRuns claimed =
  [ PlannedRun
      { plannedId = ownIdOf "package" subject
      , plannedRepo = subject
      , plannedSha = ""
      , plannedCommand = langCommand plan
      , plannedFetch = fetchCommand emptyFolder plan
      , plannedPackages = ""
      , plannedTest = testCommand plan (langTest plan)
      , plannedSources = langSources plan
      , plannedLocalnet = Nothing
      , plannedRerun = Just (NoRerun "it runs no tests")
      , plannedMembers = []
      , plannedSkip = Nothing
      }
  | (subject, plan) <- packagePlans claimed
  ]

-- | All runs of a review, in order: the first delivered repository's own
-- runs, the runs that install the package versions the report claims, and
-- the other repositories' own runs, up to their limit, then the runs the
-- model asked for. The installs come second, so that a delivery of many
-- repositories leaves room for them. A repository whose build files could
-- not be read gets no run. A run the model asked for that is past its
-- limit or cannot be planned is not started, and says why. Each own run
-- names the LocalNet version it may run once more on, or says why there is
-- none.
planAll :: TestLimits -> Versions -> [Text] -> (Target -> Maybe ProjectFiles) -> Plan -> [PlannedRun]
planAll limits versions imageSdks filesAt plan =
  take (testPlannedRuns limits) (concatMap own first <> packageRuns (planPackages plan) <> concatMap own others)
    <> zipWith queuedPlan [1 ..] (Sandbox.planQueued plan)
  where
    targets = planTargets plan
    (first, others) = splitAt 1 targets
    own target =
      [ run{plannedRerun = Just rerun}
      | files <- maybeToList (filesAt target)
      , let rerun = either NoRerun RerunOn (versionToRun files versions)
      , run <- planRepo imageSdks target files
      ]
    queuedPlan number run = either notPlanned id $ do
      target <- maybe (Left "the review knows no delivered commit of this repository") Right delivered
      files <- maybe (Left "the build files of the repository could not be read") Right (filesAt target)
      if number > testAgentRuns limits then Left ("at most " <> T.pack (show (testAgentRuns limits)) <> " runs per review") else planQueued versions imageSdks target files run
      where
        delivered = find ((== queuedRepo run) . targetRepo) targets
        notPlanned why =
          PlannedRun
            { plannedId = queuedId run
            , plannedRepo = queuedRepo run
            , plannedSha = maybe "" targetSha delivered
            , plannedCommand = fromRight "" (templateCommand (queuedTemplate run) (queuedArgs run))
            , plannedFetch = ""
            , plannedPackages = ""
            , plannedTest = ""
            , plannedSources = []
            , plannedLocalnet = Nothing
            , plannedRerun = Nothing
            , plannedMembers = []
            , plannedSkip = Just why
            }

-- | How many reruns of the delivery's own runs a session may make: the
-- places that their limit leaves after them and the runs that install the
-- claimed package versions. Of the runs that 'planAll' planned, only these
-- have a 'plannedRerun'.
rerunPlaces :: TestLimits -> [PlannedRun] -> Int
rerunPlaces limits planned = testPlannedRuns limits - length (mapMaybe plannedRerun planned)
