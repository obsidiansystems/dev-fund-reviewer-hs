-- | What a log says of each failed test, cut out of the output of the
-- runner that ran it.
--
-- The reports read are cargo's, vitest's and jest's, in each package's
-- lines apart where a runner of several packages puts the package before
-- each line.
module Dfreview.Sandbox.Output.Reports
  ( Report (..)
  , failedReports
  ) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, firstMatch, matches, regex)
import Dfreview.Sandbox.Output.Counts (runnerPrefix)
import Dfreview.Sandbox.Output.Counts.Cargo (startsTestOutput)

-- | What a log says of a failed test, or of several that failed with the
-- same error.
data Report = Report
  { reportTests :: Int
  -- ^ How many failed tests it reports.
  , reportLines :: [Text]
  -- ^ Its lines, without the one that names the test.
  }
  deriving stock (Eq, Show)

-- | The report of each failed test in a log, given the log's lines without
-- their colour codes.
failedReports :: [Text] -> [Report]
failedReports = concatMap reportsIn . byPackage
  where
    reportsIn = cargoReports <> vitestReports <> jestReports

-- | The report of one failed test, from its lines.
ofOne :: [Text] -> Report
ofOne ls = Report{reportTests = 1, reportLines = ls}

-- | A log's lines, each package's apart and without the package, where a
-- runner of several packages' scripts puts it before each line, as pnpm,
-- Yarn and turbo do. The lines with none are one group.
byPackage :: [Text] -> [[Text]]
byPackage ls = map reverse (Map.elems (Map.fromListWith (<>) (map split ls)))
  where
    split l = case firstMatch runnerPrefix l of
      Just prefix -> (prefix, [T.drop (T.length prefix) l])
      Nothing -> ("", [l])

-- | Each line that starts a part of a runner's output, with the lines
-- after it up to the next that starts one.
parts :: (Text -> Bool) -> [Text] -> [(Text, [Text])]
parts starts ls = case dropWhile (not . starts) ls of
  [] -> []
  line : rest ->
    let (body, more) = break starts rest
     in (line, body) : parts starts more

-- | Whether a line starts with some words, however far it is indented.
startsWith :: Text -> Text -> Bool
startsWith key line = key `T.isPrefixOf` T.stripStart line

-- | What cargo printed for each failed test: the lines after its
-- @---- <test> stdout ----@ in the part that @failures:@ starts. A line
-- @---- <test> stderr ----@ among them starts what the same test wrote to
-- stderr. The tests in the part that @successes:@ starts, which
-- @--show-output@ prints, passed.
cargoReports :: [Text] -> [Report]
cargoReports ls =
  [ ofOne report
  | ("failures:", failures) <- parts (\l -> l == "successes:" || l == "failures:") ls
  , (_, report) <- parts startsTestOutput failures
  ]

-- | vitest's report of each failed test, and of each test file that failed
-- outside its tests: the error under its @FAIL file > test@ or
-- @FAIL file [ file ]@ line, up to a line of @⎯@. Tests that failed with
-- the same error each have their line above it, and their one report comes
-- with their number.
vitestReports :: [Text] -> [Report]
vitestReports [] = []
vitestReports ls@(line : rest)
  | heading line = Report{reportTests = length heads, reportLines = body} : vitestReports more
  | otherwise = vitestReports rest
  where
    (heads, after) = span heading ls
    (body, more) = break ("⎯" `T.isPrefixOf`) after
    heading l = startsWith "FAIL " l && (" > " `T.isInfixOf` l || " [ " `T.isInfixOf` l)

-- | jest's report of each failed test, and of each test file that did not
-- run: the lines after a @●@ line, up to the next 'jestPart'. The blocks
-- that 'jestNotices' names report no failure, and the summary that jest
-- prints after many files repeats the reports.
jestReports :: [Text] -> [Report]
jestReports ls =
  [ ofOne report
  | (line, report) <- parts (matches jestPart) (takeWhile (not . startsWith "Summary of all failing tests") ls)
  , startsWith "● " line
  , T.strip line `notElem` jestNotices
  ]

-- | A line that starts a part of jest's output: a @●@ block, a file's
-- result or the totals.
jestPart :: Regex
jestPart = regex "^\\s*(?:● |PASS |FAIL |Test Suites:)"

-- | The lines of the @●@ blocks that report no failure: a file's console
-- output, and jest's own warnings about its configuration. They are
-- compared whole, since a test's line can start with the same words.
jestNotices :: [Text]
jestNotices = ["● Console", "● Validation Warning:", "● Deprecation Warning:"]
