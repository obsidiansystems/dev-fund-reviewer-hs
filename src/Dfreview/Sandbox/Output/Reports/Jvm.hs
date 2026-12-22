-- | The failed tests that the JVM's test runners report. Each prints a line
-- that names the test, and its error under it.
--
-- It reads these lines, among others:
--
-- * surefire, which Maven runs: @[ERROR] com.acme.LedgerIT.submits -- Time
--   elapsed: 2.0 s <<< ERROR!@.
-- * Gradle: @LedgerIT > submits() FAILED@.
-- * ScalaTest, as sbt prints it: @[info] - submits *** FAILED ***@, and
--   @[info] com.acme.LedgerSpec *** ABORTED ***@ for a suite that stopped.
module Dfreview.Sandbox.Output.Reports.Jvm
  ( surefireReports
  , gradleReports
  , scalaTestReports
  ) where

import Data.Char (isSpace)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Output.Counts.Jvm (failedGradleTest)
import Dfreview.Sandbox.Output.Reports.Common (Report, ofOne, parts, startsWith)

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

-- | ScalaTest's report of each failed test, and of each suite that stopped,
-- which counts as one: the first line after the one that names it, and each
-- cause after that, up to a canceled test, which has causes too and did not
-- fail. The other lines are not read, as the name of the next test's scope
-- can stand among them, indented as an error is.
scalaTestReports :: [Text] -> [Report]
scalaTestReports ls =
  [ ofOne (message <> filter (startsWith "Cause: ") rest)
  | (_, report) <- parts (\l -> any (`T.isInfixOf` l) scalaTestFailed) (mapMaybe (T.stripPrefix "[info] ") ls)
  , let (message, rest) = splitAt 1 (takeWhile (not . T.isInfixOf " !!! CANCELED !!!") report)
  ]

-- | ScalaTest's marks of a test that failed and of a suite that stopped.
scalaTestFailed :: [Text]
scalaTestFailed = [" *** FAILED ***", " *** ABORTED ***"]
