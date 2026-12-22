-- | The failed tests that the JVM's test runners report. Each prints a line
-- that names the test, and its error under it.
--
-- It reads these lines, among others:
--
-- * surefire, which Maven runs: @[ERROR] com.acme.LedgerIT.submits -- Time
--   elapsed: 2.0 s <<< ERROR!@.
-- * Gradle: @LedgerIT > submits() FAILED@.
module Dfreview.Sandbox.Output.Reports.Jvm
  ( surefireReports
  , gradleReports
  ) where

import Data.Char (isSpace)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Output.Counts.Jvm (failedGradleTest)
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

-- | Gradle's report of each failed test, @initializationError@ among them,
-- its name for a class that failed outside its tests: the lines indented
-- under the one that names it.
gradleReports :: [Text] -> [Report]
gradleReports ls =
  [ ofOne (takeWhile blankOrIndented report)
  | (_, report) <- parts failedGradleTest ls
  ]
  where
    blankOrIndented = T.all isSpace . T.take 1
