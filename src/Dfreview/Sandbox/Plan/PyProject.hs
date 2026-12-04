-- | The planner of Python projects: wheels of the declared dependencies
-- fetched in phase 1, then an offline install of them and pytest in
-- phase 2. Only dependencies the files declare are fetched, and only as
-- wheels, so nothing from the repository or its dependencies runs while the
-- network is on.
module Dfreview.Sandbox.Plan.PyProject
  ( pythonPlan
  ) where

import Data.List (nub)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Plan.Python
import Dfreview.Sandbox.Project (ProjectFiles, filesOf, hasFile)
import Dfreview.Sandbox.Shell (shellQuote)
import Dfreview.Types.Sandbox ()

-- | The dependencies a project declares: the build system's, the project's
-- own, the first test extra group there is, and the requirements file's.
pythonDeps :: ProjectFiles -> [Text]
pythonDeps files =
  nub
    ( build
        <> fromMaybe [] (filesOf "pyproject.toml" files <&> \py -> tomlArray py "project" "dependencies")
        <> extra
        <> fromMaybe [] (filesOf "requirements.txt" files <&> requirementLines)
    )
  where
    declared = fromMaybe [] (filesOf "pyproject.toml" files <&> \py -> filter isRequirement (tomlArray py "build-system" "requires"))
    build = if null declared then ["setuptools", "wheel"] else declared
    extra = case filesOf "pyproject.toml" files of
      Just py -> concatMap (tomlArray py "project.optional-dependencies") ["test", "tests", "testing", "dev"]
      Nothing -> []

-- | The version setuptools-scm should report: a shallow clone carries no
-- tag history.
tagVersion :: Text -> Text
tagVersion ref = case T.splitOn "." (T.takeWhile (\c -> c >= '0' && c <= '9' || c == '.') ref) of
  parts@(first : _)
    | not (T.null first) -> T.intercalate "." (take 3 parts)
  _ -> "0.0.0"

-- | The plan of a Python project.
pythonPlan :: ProjectFiles -> Text -> LangPlan
pythonPlan files ref =
  LangPlan
    { langFetch = tc <> "cd /w && python -m pip download --only-binary=:all: --dest /w/wheels " <> T.unwords quoted
    , langTest =
        Just
          ( tc
              <> install
              <> " && echo '[dfreview] setup done' && python -m pytest --verbosity=0"
          )
    , langWords = "pip download of wheels, then an offline install and pytest"
    }
  where
    tc = pythonToolchain (pythonMinor (filesOf "pyproject.toml" files))
    pytest = pytestWanted (filesOf "pyproject.toml" files) (filesOf "requirements.txt" files) (hasFile "pytest.ini" files || hasFile "conftest.py" files)
    declared = pythonDeps files
    tools = nub (declared <> ["pytest" | pytest])
    quoted = map shellQuote (filter isRequirement tools)
    -- setuptools-scm reads the tags of the clone, which a shallow clone has
    -- none of, so the version it should report is said.
    scm = any (\r -> T.isInfixOf "setuptools-scm" r || T.isInfixOf "setuptools_scm" r || T.isInfixOf "hatch-vcs" r) declared
    pretend
      | scm = "export SETUPTOOLS_SCM_PRETEND_VERSION=" <> shellQuote (tagVersion ref) <> " && "
      | otherwise = ""
    install =
      "python -m venv /w/venv && . /w/venv/bin/activate && pip install --no-index --find-links /w/wheels "
        <> T.unwords (map shellQuote tools)
        <> " && "
        <> pretend
        <> "pip install --no-index --find-links /w/wheels --no-build-isolation ."

(<&>) :: Functor f => f a -> (a -> b) -> f b
(<&>) = flip fmap

infixl 1 <&>
