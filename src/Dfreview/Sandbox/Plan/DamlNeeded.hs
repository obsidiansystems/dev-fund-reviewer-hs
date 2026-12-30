-- | The builds of Daml packages whose DARs other packages take.
--
-- A package may take such a DAR by a name that a script of the team gives it,
-- while @dpm build --all@ knows only the name that the version of its package
-- makes. So each is built alone, under the name that is asked for. A build
-- that fails does not stop the run, since its package can be other people's
-- code, the errors of which are not the delivery's: the log then says that the
-- DAR was not built, and the build that takes it that it is not there.
module Dfreview.Sandbox.Plan.DamlNeeded
  ( DarBuild (..)
  , neededBuilds
  ) where

import Data.Graph (flattenSCCs, stronglyConnComp)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Shell (shellQuote)
import System.FilePath (makeRelative)

-- | The build of a DAR that another package takes.
data DarBuild = DarBuild
  { buildDar :: FilePath
  -- ^ The DAR, from the root of the repository.
  , buildIn :: FilePath
  -- ^ The folder of its package.
  , buildTakes :: [FilePath]
  -- ^ The DARs that this package takes itself, from the root too.
  }

-- | The commands of these builds, each after those of the DARs that its
-- package takes. One whose DAR is there builds nothing: the step between the
-- phases made it, and @dpm build@ would compile its package once more.
neededBuilds :: [DarBuild] -> [Text]
neededBuilds builds = map command (flattenSCCs (stronglyConnComp keyed))
  where
    keyed = [(build, dar, takes) | build@DarBuild{buildDar = dar, buildTakes = takes} <- builds]
    command DarBuild{buildDar = dar, buildIn = package} =
      "{ [ -e " <> quoted dar <> " ] || " <> build <> " || echo " <> quoted (failed dar) <> "; }"
      where
        build = "(cd " <> quoted package <> " && dpm build -o " <> quoted (makeRelative package dar) <> ")"
    failed dar = "[dfreview] " <> dar <> " was not built, and the run goes on"
    quoted = shellQuote . T.pack
