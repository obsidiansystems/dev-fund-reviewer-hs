-- | The build files of a delivered repository, read at the commit the
-- review pins. The planners of "Dfreview.Sandbox.Plan" read only what this
-- record holds, so a plan is decided by pure functions on files.
module Dfreview.Sandbox.Project
  ( ProjectFiles (..)
  , emptyFiles
  , filesFound
  , filesOf
  , hasFile
  , wantedFiles
  , damlFiles
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)

-- | The files of a repository root that the build-and-test planners read.
-- The map holds only the files that exist at the delivered commit; every
-- other read comes back empty.
newtype ProjectFiles = ProjectFiles {projectMap :: Map FilePath Text}
  deriving stock (Eq, Show)

-- | A repository with no build files read.
emptyFiles :: ProjectFiles
emptyFiles = ProjectFiles Map.empty

-- | The text of one build file, or 'Nothing' when it is not there.
filesOf :: FilePath -> ProjectFiles -> Maybe Text
filesOf path (ProjectFiles files) = Map.lookup path files

-- | Whether a build file is there.
hasFile :: FilePath -> ProjectFiles -> Bool
hasFile path files = isJust (filesOf path files)

-- | Every file the bot reads of a repository root at its commit, to plan
-- its runs: build files, the version files that may pin a Splice version,
-- and the READMEs, which may pin one too. A path that is not in the
-- repository simply comes back as missing.
wantedFiles :: [FilePath]
wantedFiles = builds <> versions <> readmes
  where
    builds =
      [ "package.json"
      , "package-lock.json"
      , "npm-shrinkwrap.json"
      , "pnpm-lock.yaml"
      , "yarn.lock"
      , "Cargo.toml"
      , "Cargo.lock"
      , "rust-toolchain"
      , "rust-toolchain.toml"
      , "go.mod"
      , "pyproject.toml"
      , "setup.py"
      , "requirements.txt"
      , "pytest.ini"
      , "conftest.py"
      , "daml.yaml"
      , "multi-package.yaml"
      , "pom.xml"
      , "build.gradle"
      , "build.gradle.kts"
      , "build.sbt"
      , "gradle/wrapper/gradle-wrapper.properties"
      ]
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

-- | The build files that exist of the paths 'wantedFiles' names.
filesFound :: [(FilePath, Maybe Text)] -> ProjectFiles
filesFound = ProjectFiles . Map.fromList . mapMaybe pick
  where
    pick (path, Just text) = Just (path, text)
    pick (_, Nothing) = Nothing

-- | The build files of a Daml package or project.
damlFiles :: [FilePath]
damlFiles = ["daml.yaml", "multi-package.yaml"]
