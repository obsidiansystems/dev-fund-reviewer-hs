-- | The planner for Haskell projects that Cabal builds: @cabal update@ and the
-- download of every package that the build and the tests need in phase 1, the
-- build of these packages in a step of its own, then @cabal build all@ and
-- @cabal test all@ in phase 2.
--
-- The run image has one GHC and no Stack, so a project with only the files of
-- Stack, @stack.yaml@ and @package.yaml@, gets no run.
--
-- Phase 1 reads the project's own @cabal.project@. That file can name a program
-- of the repository as the compiler, and Cabal asks the compiler for its
-- version, so phase 1 can run code of the repository, as it does for a JVM
-- build.
module Dfreview.Sandbox.Plan.Cabal
  ( cabalPlan
  , targetsCommand
  ) where

import Data.Text (Text)
import Dfreview.Sandbox.Output.Counts (ownBuild)
import Dfreview.Sandbox.Plan.Common

-- | The plan for a Cabal project. Its settings file and its packages are under
-- @\/w@, where phase 2 finds them again.
--
-- Phase 1 downloads twice. A package that @cabal.project@ takes from a git
-- repository counts as changed after the call that cloned it, and phase 2 would
-- then ask the repository again, without a network. The second call settles it.
cabalPlan :: LangPlan
cabalPlan =
  emptyPlan
    { langEnv = [("CABAL_CONFIG", settingsFile), ("CABAL_DIR", "/w/home/.cabal")]
    , langSources = ["cabal"]
    , langFetch =
        [ writeLines settingsFile settings
        , "echo \"jobs: $DFR_CPUS\" >> " <> settingsFile
        , "cabal update"
        , download
        , download
        ]
    , langPackages = [buildOf "all" <> " --only-dependencies"]
    , langTest = [buildThen ownBuild (buildOf "all") (testsOf "all")]
    , langCommand = "cabal build all; cabal test all"
    }
  where
    settingsFile = "/w/cabal.config"
    download = "cabal build all --enable-tests --only-download"

-- | The commands of a run that the model asks for: the build of these targets,
-- such as a package or a test suite, and their tests when it succeeded.
targetsCommand :: Text -> Text
targetsCommand targets = chain [buildOf targets, testsOf targets]

-- | The build of these targets, such as @all@, and their tests. Both have the
-- @--enable-tests@ of the download. Without it Cabal would plan the tests
-- again, offline, and could leave out a suite that does not fit the versions it
-- then takes. With @--keep-going@ a package that fails stops only those that
-- need it, so the tests of the others still run. @-j1@ keeps the tests of two
-- packages from printing at the same time.
buildOf, testsOf :: Text -> Text
buildOf targets = "cabal build " <> targets <> " --enable-tests --keep-going"
testsOf targets = "cabal test " <> targets <> " --enable-tests --test-show-details=direct --keep-going -j1"

-- | Cabal's settings, but for the number of its jobs, which the plan takes from
-- @DFR_CPUS@, the container's number of processors. Without optimisation the
-- 174 packages that this repository needs already take most of the time that a
-- step has. A project's own @cabal.project@ still wins over these settings.
settings :: [Text]
settings =
  [ "repository hackage.haskell.org"
  , "  url: https://hackage.haskell.org/"
  , "  secure: True"
  , ""
  , "remote-repo-cache: /w/home/.cabal/packages"
  , "optimization: False"
  , "documentation: False"
  ]
