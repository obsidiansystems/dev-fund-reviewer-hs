-- | The planner for Go modules: @go mod download@ in phase 1, then
-- @go test .\/...@ in phase 2 with the module proxy switched off.
module Dfreview.Sandbox.Plan.Go
  ( goPlan
  , goMinor
  ) where

import Data.Char (isDigit)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text qualified as T
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Project (ProjectFiles, filesOf)
import Text.Read (readMaybe)

-- | The minor version of Go that @go.mod@ names in its @go 1.N@ line, or 0
-- when it names none.
goMinor :: ProjectFiles -> Int
goMinor files = fromMaybe 0 $ do
  text <- filesOf "go.mod" files
  line <- listToMaybe (filter (T.isPrefixOf "go 1.") (map T.strip (T.lines text)))
  readMaybe (T.unpack (T.takeWhile isDigit (T.drop 5 line)))

-- | The plan for a Go module. In phase 2, @GOPROXY=off@ makes any download
-- an error instead of a hang, and @-mod=mod@ lets Go use the modules that
-- phase 1 put into its cache.
goPlan :: ProjectFiles -> LangPlan
goPlan files =
  emptyPlan
    { langEnv = goToolchain (goMinor files)
    , langSources = ["go"]
    , langFetch = ["go mod download"]
    , langSetup = ["export GOFLAGS=-mod=mod GOPROXY=off"]
    , langTest = ["go test ./..."]
    , langCommand = "go test"
    }
