-- | The failed tests that the JVM's test runners report. Each prints a line
-- that names the test, and its error under it.
--
-- It reads these lines, among others:
--
-- * surefire, which Maven runs: @[ERROR] com.acme.LedgerIT.submits -- Time
--   elapsed: 2.0 s <<< ERROR!@.
module Dfreview.Sandbox.Output.Reports.Jvm
  ( surefireReports
  ) where

import Data.Char (isSpace)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Output.Reports.Common (Report, ofOne, parts)

-- | surefire's report of each test that failed or stopped on an error: the
-- lines after the one that ends in its mark, up to a blank line. The line of
-- the whole class goes on after the mark, and the @Results:@ part, which
-- names each test again, has none.
surefireReports :: [Text] -> [Report]
surefireReports ls =
  [ ofOne (takeWhile (not . T.all isSpace) report)
  | (_, report) <- parts (\l -> any (`T.isSuffixOf` l) surefireFailed) ls
  ]

-- | surefire's marks at the end of the line of a failed test.
surefireFailed :: [Text]
surefireFailed = [" <<< FAILURE!", " <<< ERROR!"]
