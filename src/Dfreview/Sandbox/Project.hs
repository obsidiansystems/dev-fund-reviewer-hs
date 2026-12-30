-- | The build files of a delivered repository, read at the commit the
-- review pins. The planners of "Dfreview.Sandbox.Plan" read only what this
-- record holds, so a plan is decided by pure functions on files.
module Dfreview.Sandbox.Project
  ( ProjectFiles (..)
  , emptyFiles
  , filesFound
  , filesOf
  , hasFile
  , filesIn
  , nodeVersionFiles
  , workflowsOf
  , wantedFiles
  , damlFiles
  , damlInRoot
  , cabalInRoot
  , packageCap
  , neededCap
  , folderCap
  , insideRepository
  , holds
  , folderFiles
  , projectFolders
  , foldersNotBuilt
  ) where

import Data.Char (isAlphaNum, isAscii)
import Data.Containers.ListUtils (nubOrd)
import Data.List (isInfixOf, isPrefixOf, nubBy, sortOn, stripPrefix, (\\))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Workspace (skipFolders)
import System.FilePath (isExtensionOf, replaceFileName, splitDirectories, takeDirectory, (</>))

-- | The files of a repository that the build-and-test planners read.
-- The map holds only the files that exist at the delivered commit; every
-- other read comes back empty.
data ProjectFiles = ProjectFiles
  { projectMap :: Map FilePath Text
  , projectPaths :: Maybe (Set FilePath)
  -- ^ Every path of the repository at the commit, when GitHub listed them.
  , projectNeeded :: [FilePath]
  -- ^ The folders of the Daml packages that the review builds by itself only
  -- because another package takes a DAR of theirs.
  }
  deriving stock (Eq, Show)

-- | A repository with no build files read.
emptyFiles :: ProjectFiles
emptyFiles = ProjectFiles Map.empty Nothing []

-- | The text of one build file, or 'Nothing' when it is not there.
filesOf :: FilePath -> ProjectFiles -> Maybe Text
filesOf path files = Map.lookup path (projectMap files)

-- | Whether a build file is there.
hasFile :: FilePath -> ProjectFiles -> Bool
hasFile path files = isJust (filesOf path files)

-- | The build files of the project in a folder, as its planner reads those
-- of a root, and the workflows of the repository. A Daml package's are left
-- out: the Daml packages in folders are built together. Where the folder has
-- none of 'nodeVersionFiles', the root's count, since nvm looks in the folders
-- above too.
filesIn :: FilePath -> ProjectFiles -> ProjectFiles
filesIn folder files = emptyFiles{projectMap = workflowsOf files <> if namesNode then inFolder else inFolder <> ofRoot}
  where
    namesNode = any (`Map.member` inFolder) nodeVersionFiles
    ofRoot = Map.restrictKeys ofRepository (Set.fromList nodeVersionFiles)
    ofRepository = projectMap files
    inFolder =
      Map.fromList
        [ (path, text)
        | (full, text) <- Map.toList ofRepository
        , Just path <- [stripPrefix (folder <> "/") full]
        , path `notElem` damlFiles
        ]

-- | The files that name the version of Node that a project runs on, the one
-- that counts first when both are there.
nodeVersionFiles :: [FilePath]
nodeVersionFiles = [".nvmrc", ".node-version"]

-- | The workflows of the repository that the review read, by their paths. A
-- project in a folder has its tests run by these too.
workflowsOf :: ProjectFiles -> Map FilePath Text
workflowsOf = Map.filterWithKey (\path _ -> isWorkflow path) . projectMap

-- | Every file the bot reads of a repository root at its commit, to plan
-- its runs: build files, the version files that may pin a Splice version,
-- and the READMEs, which may pin one too. A path that is not in the
-- repository simply comes back as missing. The @.cabal@ file of a package
-- and a workflow have no fixed name, so 'folderFiles' names them.
wantedFiles :: [FilePath]
wantedFiles = plannerFiles <> damlFiles <> versions <> readmes
  where
    versions =
      [ ".env"
      , "quickstart/.env"
      , "Makefile"
      , "compose.yaml"
      , "docker-compose.yml"
      , "docker-compose.yaml"
      , "scripts/src/lib/version-config.json"
      ]
    readmes = ["README.md", "README.rst", "README.adoc", "readme.md", "Readme.md"]

-- | The files that the planners read of a project other than a Daml one, in
-- the root or in its folder.
plannerFiles :: [FilePath]
plannerFiles = "package.json" : lockFiles <> buildFiles <> others <> nodeVersionFiles
  where
    others =
      [ ".yarnrc.yml"
      , "Cargo.lock"
      , "rust-toolchain"
      , "rust-toolchain.toml"
      , "requirements.txt"
      , "pytest.ini"
      , "conftest.py"
      , "gradle/wrapper/gradle-wrapper.properties"
      ]

-- | The build files that exist of the paths read.
filesFound :: [(FilePath, Maybe Text)] -> ProjectFiles
filesFound found = emptyFiles{projectMap = Map.fromList (mapMaybe pick found)}
  where
    pick (path, Just text) = Just (path, text)
    pick (_, Nothing) = Nothing

-- | The build files of a Daml package or project.
damlFiles :: [FilePath]
damlFiles = ["daml.yaml", "multi-package.yaml"]

-- | Whether the root of a repository holds a Daml package or project.
damlInRoot :: ProjectFiles -> Bool
damlInRoot files = any (`hasFile` files) damlFiles

-- | Whether the root of a repository holds a Cabal project or package.
cabalInRoot :: ProjectFiles -> Bool
cabalInRoot files = cabalProject `Set.member` withCabalProjects (Map.keysSet (projectMap files))

-- | These paths, and a @cabal.project@ beside each package's @.cabal@ file.
-- That file has the name of its package, and Cabal takes a folder with one
-- and no @cabal.project@ for a project of that package alone.
withCabalProjects :: Set FilePath -> Set FilePath
withCabalProjects paths = paths <> Set.map (`replaceFileName` cabalProject) (packageDescriptions paths)

-- | The file of a Cabal project.
cabalProject :: FilePath
cabalProject = "cabal.project"

-- | Those of these paths that are the @.cabal@ file of a package.
packageDescriptions :: Set FilePath -> Set FilePath
packageDescriptions = Set.filter (".cabal" `isExtensionOf`)

-- | Whether a path is that of a workflow which GitHub runs for a repository.
isWorkflow :: FilePath -> Bool
isWorkflow path = takeDirectory path == ".github/workflows" && any (`isExtensionOf` path) [".yml", ".yaml"]

-- | The build files of a Rust, Python, Go, Maven, Gradle, sbt or Cabal
-- project, but for a package's @.cabal@ file, whose name is not fixed.
buildFiles :: [FilePath]
buildFiles = concat buildKinds

-- | These build files, those of each kind of project in a list of their own.
buildKinds :: [[FilePath]]
buildKinds =
  [ ["Cargo.toml"]
  , ["pyproject.toml", "setup.py"]
  , ["go.mod"]
  , ["pom.xml"]
  , ["build.gradle", "build.gradle.kts"]
  , ["build.sbt"]
  , [cabalProject]
  ]

-- | The lock files of a Node project, which a package of a workspace or a
-- template seldom has.
lockFiles :: [FilePath]
lockFiles = ["package-lock.json", "npm-shrinkwrap.json", "pnpm-lock.yaml", "yarn.lock"]

-- | The folders, by name at any depth, that hold no project of the
-- delivery's own: those a search of its code skips too, other people's
-- code, test material and templates.
leftOut :: [FilePath]
leftOut = skipFolders <> ["vendored", "third_party", "testdata", "test-data", "fixtures", "template", "templates"]

-- | The most Daml packages in folders that the review tests, and the most
-- Daml files of folders that 'folderFiles' names.
packageCap :: Int
packageCap = 10

-- | The most Daml packages that are 'projectNeeded'. A project with a copy of
-- Splice's token standard can need 14 packages of it.
neededCap :: Int
neededCap = 20

-- | The most projects in folders, besides the Daml packages, that the review
-- runs.
folderCap :: Int
folderCap = 3

-- | The most workflows of a repository that the review reads.
workflowCap :: Int
workflowCap = 10

-- | The build files in folders that the review reads, given every path of a
-- repository: when its root holds no Daml project, each folder's
-- @multi-package.yaml@, which stands for the packages it lists, and the
-- other packages' @daml.yaml@, 'packageCap' at most; then the other build
-- files of the folders 'projectFolders' takes; and last those that only the
-- list of paths can name: the @.cabal@ files of these folders and of the root,
-- and the repository's workflows, 'workflowCap' at most, when one of these
-- holds a Rust project.
folderFiles :: Set FilePath -> [FilePath]
folderFiles paths =
  daml <> [folder </> name | folder <- taken, name <- plannerFiles, has folder name] <> descriptions <> workflows
  where
    has = holdsFile paths
    taken = projectFolders paths
    descriptions = [path | path <- Set.toList (packageDescriptions paths), takeDirectory path `elem` "." : taken]
    workflows
      | any (`has` "Cargo.toml") ("" : taken) = take workflowCap (filter isWorkflow (Set.toList paths))
      | otherwise = []
    found = folders paths
    projects = filter (`has` "multi-package.yaml") found
    packages = [folder | folder <- found, has folder "daml.yaml", not (any (`holds` folder) projects)]
    daml
      | any (`Set.member` paths) damlFiles = []
      | otherwise = take packageCap (map (</> "multi-package.yaml") projects <> map (</> "daml.yaml") packages)

-- | The folders of the projects of Node, Rust, Python, Go, Maven, Gradle, sbt
-- or Cabal that the review runs, given every path of a repository: the first
-- 'folderCap' of its 'foldersWithProject', or none when its root holds a
-- build file.
projectFolders :: Set FilePath -> [FilePath]
projectFolders paths
  | any (`Set.member` withCabal) ("package.json" : buildFiles <> damlFiles) = []
  | otherwise = take folderCap (foldersWithProject paths)
  where
    withCabal = withCabalProjects paths

-- | The folders of a repository with a project other than a Daml one, given
-- its paths, the fewest path parts first. A Node project needs one of
-- 'lockFiles', and any other a build file of a kind that the root does not
-- hold, since the root's own build may take in the folders of its kind. That
-- of a Go module does not: @go test .\/...@ leaves out a module in a folder.
-- A folder inside one taken is not taken again.
foldersWithProject :: Set FilePath -> [FilePath]
foldersWithProject paths = nubBy holds (filter project (folders paths))
  where
    withCabal = withCabalProjects paths
    has = holdsFile withCabal
    notInRoot = [file | kind <- buildKinds, not (any (`Set.member` withCabal) kind), file <- kind]
    project folder = any (has folder) ("go.mod" : notInRoot) || has folder "package.json" && any (has folder) lockFiles

-- | The folders with a project that the review does not build and test by
-- itself, given those of the Daml packages that it tests and every path of a
-- repository: the folders of the other Daml packages, and those of
-- 'foldersWithProject' that 'projectFolders' does not take. One in a folder
-- @src\/test@ is left out, since it holds what the tests of another project
-- build or read.
foldersNotBuilt :: [FilePath] -> Set FilePath -> [FilePath]
foldersNotBuilt built paths = nubOrd (filter (not . inTests) ((packages \\ built) <> others))
  where
    packages = [folder | folder <- folders paths, holdsFile paths folder "daml.yaml"]
    others = foldersWithProject paths \\ projectFolders paths
    inTests folder = ["src", "test"] `isInfixOf` splitDirectories folder

-- | The folders of a repository that the review may take, given its paths:
-- the fewest path parts first, then by name. A hidden folder is not taken,
-- nor one that is 'leftOut' or whose name is not safe on a command line,
-- nor any folder inside such a one.
folders :: Set FilePath -> [FilePath]
folders paths = sortOn (\folder -> (length (splitDirectories folder), folder)) (filter taken (Set.toList (Set.map takeDirectory paths)))
  where
    taken folder = insideRepository (T.pack folder) && not (any passedBy (splitDirectories folder))
    passedBy part = any (`isPrefixOf` part) [".", "-"] || part `elem` leftOut

-- | Whether a path is a plain one inside the repository, of characters that
-- are safe on a command line.
insideRepository :: Text -> Bool
insideRepository path =
  not (T.null path)
    && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("./_-" :: String))) path
    && not (T.isPrefixOf "/" path)
    && not (T.isInfixOf ".." path)

-- | Whether the second path is the first one, or inside it.
holds :: FilePath -> FilePath -> Bool
holds outer path = splitDirectories outer `isPrefixOf` splitDirectories path

-- | Whether a folder holds a file of that name, given every path of a
-- repository.
holdsFile :: Set FilePath -> FilePath -> FilePath -> Bool
holdsFile paths folder name = Set.member (folder </> name) paths
