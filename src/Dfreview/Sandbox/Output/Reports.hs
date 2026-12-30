-- | What a log says of each failed test, cut out of the output of the
-- runner that ran it.
--
-- This module reads the reports of cargo, go test, vitest, jest, mocha and
-- pytest. Those of @node --test@ are read in
-- "Dfreview.Sandbox.Output.Reports.NodeTest", those of the JVM's runners in
-- "Dfreview.Sandbox.Output.Reports.Jvm", and those of @dpm script@ and
-- @dpm test@ in "Dfreview.Sandbox.Output.Reports.DamlScript". Each package's
-- lines are read apart where a runner of several packages puts the package
-- before each line. A go package that failed with no failed test is reported
-- by all its lines, what its passing tests printed among them.
module Dfreview.Sandbox.Output.Reports
  ( Report (..)
  , failedReports
  ) where

import Data.Containers.ListUtils (nubOrd)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, capture, captures, firstMatch, matches, regex)
import Dfreview.Sandbox.Output.Counts (runnerPrefix)
import Dfreview.Sandbox.Output.Counts.Cargo (outputTest)
import Dfreview.Sandbox.Output.Counts.Go (goResultLine, startedTest)
import Dfreview.Sandbox.Output.Counts.Summary (framed)
import Dfreview.Sandbox.Output.Reports.Common (Report (..), namedParts, ofOne, parts, startsWith)
import Dfreview.Sandbox.Output.Reports.DamlScript (scriptReports)
import Dfreview.Sandbox.Output.Reports.Jvm (gradleReports, scalaTestReports, surefireReports)
import Dfreview.Sandbox.Output.Reports.NodeTest (nodeReports)
import Dfreview.Spec.Page (leadOf)

-- | The report of each failed test in a log, given the log's lines without
-- their colour codes.
failedReports :: [Text] -> [Report]
failedReports = concatMap reportsIn . byPackage
  where
    reportsIn =
      cargoReports
        <> goReports
        <> vitestReports
        <> jestReports
        <> mochaReports
        <> pytestReports
        <> nodeReports
        <> surefireReports
        <> gradleReports
        <> scalaTestReports
        <> scriptReports

-- | A log's lines, each package's apart and without the package, where a
-- runner of several packages' scripts puts it before each line, as pnpm,
-- Yarn and turbo do. The lines with none are one group.
byPackage :: [Text] -> [[Text]]
byPackage ls = map reverse (Map.elems (Map.fromListWith (<>) (map split ls)))
  where
    split l = case firstMatch runnerPrefix l of
      Just prefix -> (prefix, [T.drop (T.length prefix) l])
      Nothing -> ("", [l])

-- | What cargo printed for each failed test: the lines after its
-- @---- <test> stdout ----@ in the part that @failures:@ starts. A line
-- @---- <test> stderr ----@ among them starts what the same test wrote to
-- stderr. The tests in the part that @successes:@ starts, which
-- @--show-output@ prints, passed.
cargoReports :: [Text] -> [Report]
cargoReports ls =
  [ ofOne test report
  | ("failures:", failures) <- parts (\l -> l == "successes:" || l == "failures:") ls
  , (test, report) <- namedParts outputTest failures
  ]

-- | go test's report of each failed test of a failed package
-- ('goFailures', or 'goVerboseFailures' where the tests ran with @-v@),
-- read in the package's lines since the line of the package before it. A
-- package that failed with no failed test, as when its @TestMain@ stopped
-- it, is reported by all those lines.
goReports :: [Text] -> [Report]
goReports ls = case break (matches goPackage) ls of
  (_, []) -> []
  (printed, package : rest)
    | "FAIL" `T.isPrefixOf` package -> failedPackage printed <> goReports rest
    | otherwise -> goReports rest
  where
    failedPackage printed = case failures printed of
      [] -> [Report{reportTests = 1, reportName = Nothing, reportLines = printed}]
      tests -> tests
    failures printed
      | any (isJust . startedTest) printed = goVerboseFailures printed
      | otherwise = goFailures printed

-- | Each failed test's lines in a go package's output without @-v@: those
-- indented under its @--- FAIL:@ line, up to the next test's line. A test
-- whose next line is a deeper @--- FAIL:@ failed through its subtests,
-- which are reports of their own; its own report is its lines one step in
-- that are not a subtest's, and it has none when there are no such lines.
-- Each line's indent is measured once, since a line is looked at again for
-- each of the tests above it.
goFailures :: [Text] -> [Report]
goFailures ls = reports [(leadOf l, l) | l <- ls]
  where
    reports [] = []
    reports ((depth, line) : rest) = case failedGoTest line of
      Nothing -> reports rest
      Just test
        | (deeper, next) : _ <- rest
        , failure next
        , deeper > depth ->
            [ofOne test own | not (null own)] <> reports rest
        | otherwise -> ofOne test (map snd body) : reports more
      where
        (body, more) = span (\(at, l) -> at > depth && not (failure l)) rest
        own =
          [ l
          | (at, l) <- takeWhile ((> depth) . fst) rest
          , at == depth + 4
          , not (startsWith "--- " l)
          ]
    failure = isJust . failedGoTest

-- | Each failed test's lines in a go package's output with @-v@, which
-- prints them as they come: after the test's @=== RUN@ line and each
-- @=== CONT@ or @=== NAME@ line that names it again, up to the next such
-- line or a test's result. A test that printed none, where the next failed
-- test is its subtest, failed through it, and is reported by its lines.
-- Lines that report several failures come once, with their number.
goVerboseFailures :: [Text] -> [Report]
goVerboseFailures ls =
  [ Report{reportTests = share, reportName = Just test, reportLines = linesBy test}
  | test <- nubOrd reporters
  , Just share <- [Map.lookup test shares]
  ]
  where
    -- the test whose lines report each failed one: itself or a subtest
    reporters = map snd (foldr report [] (mapMaybe failedGoTest ls))
    shares = Map.fromListWith (+) [(test, 1) | test <- reporters]
    report test later = (test, reporter) : later
      where
        reporter = case later of
          (next, nextReporter) : _
            | null (linesBy test) && (test <> "/") `T.isPrefixOf` next -> nextReporter
          _ -> test
    linesBy test = Map.findWithDefault [] test printed
    -- read from the last, so that each run of a test's lines goes in front
    -- of its later ones once, and they stay in the order printed
    printed = Map.fromListWith (<>) (reverse turns)
    turns = [(test, body) | (line, body) <- parts goMark ls, Just test <- [startedTest line]]
    goMark l = "=== " `T.isPrefixOf` l || "--- " `T.isPrefixOf` l

-- | The test that a line names as failed, however far it is indented, as
-- @--- FAIL: TestLogin (0.00s)@ does.
failedGoTest :: Text -> Maybe Text
failedGoTest line = case captures goResultLine (T.stripStart line) of
  Just ["FAIL", test] -> Just test
  _ -> Nothing

-- | go test's line of a package: @ok@, @FAIL@ or @?@, the package, and its
-- time, @(cached)@ or a reason in brackets. It takes more than the patterns
-- in "Dfreview.Sandbox.Output.Counts.Go": a package that has no tests or
-- did not build is no result to count, but the next package's lines start
-- after its line too.
goPackage :: Regex
goPackage = regex "^(?:ok|FAIL|\\?)\\s+\\S+\\s+(?:[0-9.]+s\\b|\\(cached\\)|\\[)"

-- | vitest's report of each failed test, and of each test file that failed
-- outside its tests: the error under its @FAIL file > test@ or
-- @FAIL file [ file ]@ line, up to a line of @⎯@. Tests that failed with
-- the same error each have their line above it, and their one report comes
-- with their number.
vitestReports :: [Text] -> [Report]
vitestReports [] = []
vitestReports ls@(line : rest)
  | Just test <- capture vitestTest line =
      Report{reportTests = length heads, reportName = Just test, reportLines = body} : vitestReports more
  | otherwise = vitestReports rest
  where
    (heads, after) = span (matches vitestTest) ls
    (body, more) = break ("⎯" `T.isPrefixOf`) after

-- | vitest's line that names a failed test, or a file that failed outside
-- its tests, whose path stands in the brackets once more.
vitestTest :: Regex
vitestTest = regex "^\\s*FAIL +(\\S.* > .*|\\S.*(?= \\[ ))"

-- | jest's report of each failed test, and of each test file that did not
-- run: the lines after a @●@ line, up to the next 'jestPart'. The blocks
-- that 'jestNotices' names report no failure, and the summary that jest
-- prints after many files repeats the reports.
jestReports :: [Text] -> [Report]
jestReports ls =
  [ ofOne test report
  | (line, report) <- parts (matches jestPart) (takeWhile (not . startsWith "Summary of all failing tests") ls)
  , Just test <- [T.stripPrefix "● " (T.strip line)]
  , test `notElem` jestNotices
  ]

-- | A line that starts a part of jest's output: a @●@ block, a file's
-- result or the totals.
jestPart :: Regex
jestPart = regex "^\\s*(?:● |PASS |FAIL |Test Suites:)"

-- | The names of the @●@ blocks that report no failure: a file's console
-- output, and jest's own warnings about its configuration. They are
-- compared whole, since a test's name can start with the same words.
jestNotices :: [Text]
jestNotices = ["Console", "Validation Warning:", "Deprecation Warning:"]

-- | mocha's report of each failed test, and of each failed hook, which it
-- counts and lists among them: the entries of the numbered list after its
-- count of the failures, up to two blank lines in a row, each named by the
-- titles that stand over its error.
mochaReports :: [Text] -> [Report]
mochaReports ls =
  [ ofOne (named (line : titles)) report
  | (_, list) <- parts (matches mochaFailing) ls
  , (line, body) <- parts (matches mochaEntry) (upToTwoBlanks list)
  , let (titles, report) = span ("       " `T.isPrefixOf`) body
  ]
  where
    upToTwoBlanks = T.lines . fst . T.breakOn "\n\n\n" . T.unlines
    -- without the entry's number and the colon after the last title
    named = T.dropWhileEnd (== ':') . T.unwords . drop 1 . concatMap T.words

-- | mocha's count of the failures.
mochaFailing :: Regex
mochaFailing = regex "^  [0-9]+ failing$"

-- | The first line of an entry in mocha's list of the failures: its number,
-- and the first of its titles.
mochaEntry :: Regex
mochaEntry = regex "^  [0-9]+\\) "

-- | pytest's report of each failed test, after the line that names it
-- between underscores in the @FAILURES@ or @ERRORS@ section, which starts
-- with its name in a line that pytest frames with @=@: the lines of its
-- error, which start with @E@, and what the test printed. The lines
-- between them are the test's own source and the places of the calls.
-- Where none starts with @E@, as for an exception group, all are read.
pytestReports :: [Text] -> [Report]
pytestReports ls =
  [ ofOne test (errorIn trace <> printed)
  | (name, section) <- namedParts framed ls
  , name == "FAILURES" || name == "ERRORS"
  , (test, report) <- namedParts (capture pytestTest) section
  , let (trace, printed) = break (matches pytestCaptured) report
  ]
  where
    errorIn trace = case filter (T.isPrefixOf "E ") trace of
      [] -> trace
      marked -> marked

-- | pytest's line before what a test wrote to one of its outputs, as
-- @---- Captured stdout call ----@.
pytestCaptured :: Regex
pytestCaptured = regex "^-+ Captured .* -+$"

-- | pytest's line that names a test in its @FAILURES@ or @ERRORS@ section,
-- between as many underscores as the line has room for: a long name leaves
-- one on each side. The line @_ _ _ _@ between two parts of a traceback
-- names none.
pytestTest :: Regex
pytestTest = regex "^_+ ([^\\s_].*) _+$"
