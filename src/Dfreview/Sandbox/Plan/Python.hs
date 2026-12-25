-- | The planner for Python projects.
--
-- Phase 1 downloads the dependencies that the project's files declare, as
-- wheels only. A wheel is unpacked, not built, so nothing from the
-- repository or its dependencies runs while the network is reachable.
-- Phase 2 installs the wheels and the project itself offline and runs
-- pytest.
module Dfreview.Sandbox.Plan.Python
  ( pythonPlan
  , wheelPlan
  , declaredRequirements
  , requirementLines
  , isRequirement
  , pythonMinor
  ) where

import Data.List (nub)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, captures, matches, regex)
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Project (ProjectFiles, filesOf, hasFile)
import Dfreview.Sandbox.Shell (shellQuote)
import Dfreview.Toml (Table, parseToml, textAt, textsAt)
import Text.Read (readMaybe)

-- | A requirement that names a package on the index: a name, optional
-- extras, optional version limits and an optional environment marker. A
-- requirement that gives an address or a local path does not match, so the
-- plan never downloads from a place the files choose.
requirementPattern :: Regex
requirementPattern =
  regex
    "^[A-Za-z0-9][A-Za-z0-9._-]*(?:\\[[A-Za-z0-9._, -]*\\])?[ \\t]*(?:(?:===?|[<>!~]=?)[ \\t]*[A-Za-z0-9.*+!_-]+\
    \(?:,[ \\t]*(?:===?|[<>!~]=?)[ \\t]*[A-Za-z0-9.*+!_-]+)*)?(?:;[A-Za-z0-9._<>=!~\"' ()-]*)?$"

-- | Whether a line of @requirements.txt@ is a plain requirement.
isRequirement :: Text -> Bool
isRequirement = matches requirementPattern

-- | The plain requirement lines of a @requirements.txt@. Comments, options
-- such as @-r other.txt@, addresses and local paths are left out.
requirementLines :: Text -> [Text]
requirementLines text = filter isRequirement (map (T.strip . uncommented) (T.lines text))
  where
    -- pip starts a comment at a # that begins the line or follows a space
    uncommented line = case T.breakOn " #" (" " <> line) of
      (before, _) -> T.drop 1 before

-- | Every requirement the project's files declare: what the build needs
-- (setuptools and wheel when the project names nothing), the project's own
-- dependencies, its extras for testing, and @requirements.txt@. Entries
-- that are not plain requirements are dropped.
declaredRequirements :: ProjectFiles -> [Text]
declaredRequirements files = nub (filter isRequirement (buildSystem <> project <> testExtras <> requirements))
  where
    pyproject = filesOf "pyproject.toml" files >>= parseToml
    listed path = fromMaybe [] (pyproject >>= textsAt path)
    buildSystem = case filter isRequirement (listed ["build-system", "requires"]) of
      [] -> ["setuptools", "wheel"]
      named -> named
    project = listed ["project", "dependencies"]
    testExtras = concatMap (\group -> listed ["project", "optional-dependencies", group]) ["test", "tests", "testing", "dev"]
    requirements = maybe [] requirementLines (filesOf "requirements.txt" files)

-- | The minor version of Python 3 that @requires-python@ names first, or 0
-- when the project names none.
pythonMinor :: Maybe Table -> Int
pythonMinor pyproject = fromMaybe 0 $ do
  range <- pyproject >>= textAt ["project", "requires-python"]
  [minor] <- captures (regex "3\\.(\\d+)") range
  readMaybe (T.unpack minor)

-- | Whether the project uses pytest: one of its files names it, or it has
-- a pytest configuration file.
usesPytest :: ProjectFiles -> Bool
usesPytest files =
  any (maybe False (T.isInfixOf "pytest") . (`filesOf` files)) ["pyproject.toml", "requirements.txt"]
    || hasFile "pytest.ini" files
    || hasFile "conftest.py" files

-- | The plan that downloads requirements as wheels and installs them
-- offline, given the minor version of Python 3.
wheelPlan :: Int -> [Text] -> LangPlan
wheelPlan minor requirements =
  emptyPlan
    { langEnv = pythonToolchain minor
    , langSources = ["python"]
    , -- from /w, not the repository: python -m looks for modules in the current folder first, and pip takes a requirement that names a file there as that file
      langFetch = ["cd /w", "python -m pip download --only-binary=:all: --dest /w/wheels " <> wanted]
    , langSetup = ["python -m venv /w/venv", ". /w/venv/bin/activate", offlineInstall <> " " <> wanted]
    }
  where
    wanted = T.unwords (map shellQuote requirements)

-- | The start of an install from the downloaded wheels alone.
offlineInstall :: Text
offlineInstall = "pip install --no-index --find-links /w/wheels"

-- | The plan for a Python project, given the tag or commit that is
-- delivered.
--
-- Projects that take their version from git tags (setuptools-scm,
-- hatch-vcs) cannot do so here, because the clone has no tag history. The
-- plan tells them the version instead, taken from the delivered tag when
-- it looks like one.
pythonPlan :: ProjectFiles -> Text -> LangPlan
pythonPlan files ref =
  wheels
    { langSetup =
        langSetup wheels
          <> ["export SETUPTOOLS_SCM_PRETEND_VERSION=" <> shellQuote (versionOf ref) | versionFromGit]
          <> [offlineInstall <> " --no-build-isolation .", setupDone]
    , langTest = ["python -m pytest --verbosity=0" | pytest]
    , langCommand = "pytest"
    }
  where
    wheels = wheelPlan (pythonMinor (filesOf "pyproject.toml" files >>= parseToml)) wanted
    pytest = usesPytest files
    declared = declaredRequirements files
    wanted = nub (declared <> ["pytest" | pytest])
    versionFromGit = any (\requirement -> any (`T.isInfixOf` requirement) ["setuptools-scm", "setuptools_scm", "hatch-vcs"]) declared

-- | The version a tag names: @v1.2.3@ gives @1.2.3@. Anything that does
-- not start like a version, such as a commit hash, gives @0.0.0@.
versionOf :: Text -> Text
versionOf ref = case captures (regex "^v?(\\d+(?:\\.\\d+){1,2})") ref of
  Just [version] -> version
  _ -> "0.0.0"
