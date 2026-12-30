-- | The planner for the runs that install the package versions a delivery
-- report claims, one run for each registry, into an empty project. Phase 1
-- downloads the versions and their dependencies through the proxy and runs
-- none of their install scripts. Phase 2, with no network, shows that they
-- installed: npm lists them, Cargo builds a crate that depends on them, and
-- pip installs them from the downloaded wheels alone. A crate without a
-- library is only downloaded: Cargo leaves it out of the build and warns,
-- and the run's result names it ("Dfreview.Sandbox.Output").
module Dfreview.Sandbox.Plan.Packages (packagePlans, probeCrate) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Plan.Node (nodeMajor, npmFetch)
import Dfreview.Sandbox.Plan.Python (pythonMinor, wheelPlan)
import Dfreview.Sandbox.Project (emptyFiles)
import Dfreview.Sandbox.Shell (shellQuote, validPackage)
import Dfreview.Types.Claim (Ecosystem (..), PackageVersion (..), ecosystemName)

-- | The plans that install the claimed package versions, one for each
-- registry that has any, each with the registry and the versions as its run
-- names them. A package whose name or version is not safe on a command line
-- is left out, as is a version that npm or Cargo reads as a range, such as
-- @1.2@, and a second version of the same name.
packagePlans :: [PackageVersion] -> [(Text, LangPlan)]
packagePlans claimed =
  [ (ecosystemName ecosystem <> " " <> T.intercalate ", " (pinned "@" packages), packagePlan ecosystem packages)
  | (ecosystem, packages) <- Map.toList byRegistry
  ]
  where
    byRegistry = Map.fromListWith (flip (<>)) [(packageEcosystem package, [package]) | package <- wanted]
    wanted = nubOrdOn named (filter validPackage claimed)
    named package = (packageEcosystem package, packageName package)

-- | The plan for one registry's packages, with the toolchain that the
-- planner of the language takes for a project that names none.
packagePlan :: Ecosystem -> [PackageVersion] -> LangPlan
packagePlan ecosystem packages = case ecosystem of
  Npm ->
    (testedBy "npm ls")
      { langEnv = nodeToolchain (nodeMajor emptyFiles [])
      , langSources = ["npm"]
      , langFetch = ["npm init -y >/dev/null", T.unwords (npmFetch "install" : "--save-exact" : quoted "@")]
      }
  Crates ->
    (testedBy "cargo build --offline")
      { langSources = ["rust"]
      , langFetch = ["cargo init -q --vcs none --name " <> probeCrate, T.unwords ("cargo add" : quoted "@="), "cargo fetch"]
      }
  Pypi -> (wheelPlan (pythonMinor Nothing) (pinned "==" packages)){langCommand = "pip install --no-index"}
  where
    -- a plan whose test is one command, which the comment shows as it is
    testedBy command = emptyPlan{langTest = [command], langCommand = command}
    quoted between = map shellQuote (pinned between packages)

-- | The name of the empty crate that depends on the claimed ones.
probeCrate :: Text
probeCrate = "dfreview-probe"

-- | Each package at its version, with what its registry's tool puts between
-- the two.
pinned :: Text -> [PackageVersion] -> [Text]
pinned between packages = [packageName package <> between <> packageVersion package | package <- packages]
