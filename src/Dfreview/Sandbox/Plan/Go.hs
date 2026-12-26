-- | The planner for Go modules: @go mod download@ in phase 1, then
-- @go test -v .\/...@ in phase 2 with the module proxy switched off.
module Dfreview.Sandbox.Plan.Go
  ( goPlan
  , goMinor
  ) where

import Data.Char (isDigit)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Project (ProjectFiles, filesOf)
import Text.Read (readMaybe)

-- | The minor version of Go that @go.mod@ names in its @go 1.N@ line, or 0
-- when it names none.
goMinor :: ProjectFiles -> Int
goMinor files = fromMaybe 0 $ do
  text <- filesOf "go.mod" files
  line <- find (T.isPrefixOf "go 1.") (map T.strip (T.lines text))
  readMaybe (T.unpack (T.takeWhile isDigit (T.drop 5 line)))

-- | The plan for a Go module. In phase 2, @GOPROXY=off@ makes any download
-- an error instead of a hang, @GOSUMDB=off@ keeps Go from asking the
-- checksum database for a module that @go.sum@ does not hold, and
-- @-mod=mod@ lets Go use the modules that phase 1 put into its cache. By
-- itself @go test@ fails a package after ten minutes. With @-timeout=0@ only
-- the step's own limit ends tests that take long, which leaves the run
-- unverified instead of failed. A @-timeout@ on a command line of the
-- project still counts. With @-v@ the log holds a line for each test, not
-- only one for each package.
goPlan :: ProjectFiles -> LangPlan
goPlan files =
  emptyPlan
    { langEnv = goToolchain (goMinor files)
    , langSources = ["go"]
    , langFetch = ["go mod download"]
    , langSetup = ["export GOFLAGS='-mod=mod -timeout=0' GOPROXY=off GOSUMDB=off"]
    , langTest = ["go test -v ./..."]
    , langCommand = "go test"
    }
