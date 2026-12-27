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
  , wantedFiles
  , damlFiles
  , damlInRoot
  , packageCap
  , insideRepository
  , holds
  , folderFiles
  , projectFolders
  ) where

import Data.Char (isAlphaNum, isAscii)
import Data.List (isPrefixOf, nubBy, sortOn, stripPrefix)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Workspace (skipFolders)
import System.FilePath (splitDirectories, takeDirectory, (</>))

-- | The files of a repository that the build-and-test planners read.
-- The map holds only the files that exist at the delivered commit; every
-- other read comes back empty.
data ProjectFiles = ProjectFiles
  { projectMap :: Map FilePath Text
  , projectPaths :: Maybe (Set FilePath)
  -- ^ Every path of the repository at the commit, when GitHub listed them.
  }
  deriving stock (Eq, Show)

-- | A repository with no build files read.
emptyFiles :: ProjectFiles
emptyFiles = ProjectFiles Map.empty Nothing

-- | The text of one build file, or 'Nothing' when it is not there.
filesOf :: FilePath -> ProjectFiles -> Maybe Text
filesOf path files = Map.lookup path (projectMap files)

-- | Whether a build file is there.
hasFile :: FilePath -> ProjectFiles -> Bool
hasFile path files = isJust (filesOf path files)

-- | The build files of the project in a folder, as its planner reads those
-- of a root. A Daml package's are left out: the Daml packages in folders
-- are built together.
filesIn :: FilePath -> ProjectFiles -> ProjectFiles
filesIn folder files = ProjectFiles (Map.fromList inFolder) Nothing
  where
    inFolder =
      [ (path, text)
      | (full, text) <- Map.toList (projectMap files)
      , Just path <- [stripPrefix (folder <> "/") full]
      , path `notElem` damlFiles
      ]

-- | Every file the bot reads of a repository root at its commit, to plan
-- its runs: build files, the version files that may pin a Splice version,
-- and the READMEs, which may pin one too. A path that is not in the
-- repository simply comes back as missing.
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
plannerFiles = "package.json" : lockFiles <> buildFiles <> others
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
filesFound found = ProjectFiles (Map.fromList (mapMaybe pick found)) Nothing
  where
    pick (path, Just text) = Just (path, text)
    pick (_, Nothing) = Nothing

-- | The build files of a Daml package or project.
damlFiles :: [FilePath]
damlFiles = ["daml.yaml", "multi-package.yaml"]

-- | Whether the root of a repository holds a Daml package or project.
damlInRoot :: ProjectFiles -> Bool
damlInRoot files = any (`hasFile` files) damlFiles

-- | The build files of a Rust, Python, Go, Maven, Gradle or sbt project.
buildFiles :: [FilePath]
buildFiles = ["Cargo.toml", "pyproject.toml", "setup.py", "go.mod", "pom.xml", "build.gradle", "build.gradle.kts", "build.sbt"]

-- | The lock files of a Node project, which a package of a workspace or a
-- template seldom has.
lockFiles :: [FilePath]
lockFiles = ["package-lock.json", "npm-shrinkwrap.json", "pnpm-lock.yaml", "yarn.lock"]

-- | The folders, by name at any depth, that hold no project of the
-- delivery's own: those a search of its code skips too, other people's
-- code, test material and templates.
leftOut :: [FilePath]
leftOut = skipFolders <> ["vendored", "third_party", "testdata", "test-data", "fixtures", "template", "templates"]

-- | The most Daml packages in folders that the review builds, and the most
-- Daml files of folders that 'folderFiles' names.
packageCap :: Int
packageCap = 10

-- | The most projects in folders, besides the Daml packages, that the review
-- runs.
folderCap :: Int
folderCap = 3

-- | The build files in folders that the review reads, given every path of a
-- repository: when its root holds no Daml project, each folder's
-- @multi-package.yaml@, which stands for the packages it lists, and the
-- other packages' @daml.yaml@, 'packageCap' at most; then the other build
-- files of the folders 'projectFolders' takes.
folderFiles :: Set FilePath -> [FilePath]
folderFiles paths = daml <> [folder </> name | folder <- projectFolders paths, name <- plannerFiles, has folder name]
  where
    has = holdsFile paths
    found = folders paths
    projects = filter (`has` "multi-package.yaml") found
    packages = [folder | folder <- found, has folder "daml.yaml", not (any (`holds` folder) projects)]
    daml
      | any (`Set.member` paths) damlFiles = []
      | otherwise = take packageCap (map (</> "multi-package.yaml") projects <> map (</> "daml.yaml") packages)

-- | The folders of the projects of Node, Rust, Python, Go, Maven, Gradle or
-- sbt that the review runs, 'folderCap' at most, given every path of a
-- repository, the fewest path parts first; none when its root holds a build
-- file. A Node project needs one of 'lockFiles'. A folder inside one taken
-- is not taken again.
projectFolders :: Set FilePath -> [FilePath]
projectFolders paths
  | any (`Set.member` paths) ("package.json" : buildFiles <> damlFiles) = []
  | otherwise = take folderCap (nubBy holds (filter project (folders paths)))
  where
    has = holdsFile paths
    project folder = any (has folder) buildFiles || has folder "package.json" && any (has folder) lockFiles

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
