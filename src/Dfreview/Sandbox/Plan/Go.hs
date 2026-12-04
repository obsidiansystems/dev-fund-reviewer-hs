-- | The planner of Go modules: @go mod download@ in phase 1, then @go test
-- ./...@ offline in phase 2, both with no workspace, so the plan tests the
-- root module whose graph phase 1 fetched.
module Dfreview.Sandbox.Plan.Go (goPlan) where

import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Project (ProjectFiles, filesOf)

-- | The Go minor @go.mod@ names, as the image's closest toolchain is picked.
goMinor :: ProjectFiles -> Int
goMinor files = fromMaybe 0 (filesOf "go.mod" files >>= minorOf)
  where
    minorOf gomod = case map T.strip (filter (T.isPrefixOf "go 1.") (T.lines gomod)) of
      (line : _) ->
        let after = T.drop 5 line
            minor = T.takeWhile (\c -> c >= '0' && c <= '9') after
         in if T.null minor then Nothing else readInt minor
      [] -> Nothing
    readInt = readInt' . T.unpack
    readInt' s = case reads s of [(n, "")] -> Just n; _ -> Nothing

-- | The plan of a Go module. @GOWORK=off@ in both phases: a @go.work@ at
-- the root would put @go@ in workspace mode, where phase 2 stops before any
-- test.
goPlan :: ProjectFiles -> LangPlan
goPlan files =
  LangPlan
    { langFetch = tc <> "GOWORK=off go mod download"
    , langTest = Just (tc <> "GOWORK=off GOFLAGS=-mod=mod GOPROXY=off go test ./...")
    , langWords = "go mod download, then go test"
    }
  where
    tc = goToolchain (goMinor files)
