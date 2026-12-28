-- | The failures that @node --test@ reports, in its TAP output or in its
-- spec reporter's.
--
-- It reads these lines, among others:
--
-- * @not ok 2 - submits@ in the TAP output, with the error in the details
--   under it.
-- * @✖ submits (3.1ms)@ in the spec reporter's tree of a run's tests, with
--   the error under the same line in the list after @✖ failing tests:@.
module Dfreview.Sandbox.Output.Reports.NodeTest
  ( nodeReports
  ) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, capture, regex)
import Dfreview.Sandbox.Output.Reports.Common (Report (..), parts, startsWith)
import Dfreview.Spec.Page (leadOf)

-- | @node --test@'s report of each test that failed or was cancelled, as the
-- counts add them up, and of each suite that failed, which they leave out.
nodeReports :: [Text] -> [Report]
nodeReports ls = concatMap reportsOf (tapFailures ls : specFailures ls)

-- | A line that names a failure.
data Failure = Failure
  { failureDepth :: Int
  -- ^ How far the line is indented. A subtest's line is deeper than its
  -- parent's, and is printed before it.
  , failureName :: Maybe Text
  -- ^ The name of the test or the suite.
  , failureError :: [Text]
  -- ^ Its own error. There is none where only its subtests failed.
  }

-- | The failure that a line names, with its own error.
failureAt :: Text -> [Text] -> Failure
failureAt line own = Failure{failureDepth = leadOf line, failureName = capture nodeTest line, failureError = own}

-- | node's line that names a failed test or suite, in either output: the
-- name stands after the mark, and the time and 'expectedFailure' can follow
-- it.
nodeTest :: Regex
nodeTest = regex ("^\\s*(?:not ok \\d+ - |✖ )(.*?)(?: \\([\\d.]+ms\\))?(?:" <> expectedFailure <> ")?$")

-- | The mark of a test that did not fail as it should.
expectedFailure :: Text
expectedFailure = " # EXPECTED FAILURE"

-- | The reports of failures, given in the order printed. The tests that a
-- parent cancelled, as a suite does when its hook fails, wait for the
-- parent and share its report, which is empty where the parent has no
-- error. A parent that failed only through its subtests shares the report
-- before it, the last of theirs. A line with neither an error nor a report
-- before it is another tool's.
reportsOf :: [Failure] -> [Report]
reportsOf = reverse . snd . foldl' add ([], [])
  where
    add (waiting, reports) Failure{failureDepth = depth, failureName = name, failureError = own}
      | any (cancelledByParent `T.isInfixOf`) own = (depth : waiting, reports)
      | null own && null cancelled = (waiting, shared reports)
      | otherwise = (others, Report{reportTests = 1 + length cancelled, reportName = name, reportLines = own} : reports)
      where
        (cancelled, others) = span (> depth) waiting
    shared [] = []
    shared (latest : earlier) = latest{reportTests = reportTests latest + 1} : earlier

-- | The error of a test that its parent cancelled.
cancelledByParent :: Text
cancelledByParent = "test did not finish before its parent and was cancelled"

-- | The failures in TAP output: each @not ok@ line without a mark of
-- 'tapUncounted', with the error in the details under it, up to the stack
-- trace, unless only its subtests failed.
tapFailures :: [Text] -> [Failure]
tapFailures ls =
  [ failureAt line (ownError (takeWhile (not . ends) details))
  | (line, details) <- parts failed ls
  ]
  where
    failed l = startsWith "not ok " l && not (any (`T.isInfixOf` l) tapUncounted)
    ends l = startsWith "stack:" l || startsWith "..." l
    ownError details
      | any (startsWith "failureType: 'subtestsFailed'") details = []
      | otherwise = dropWhile (not . startsWith "error:") details

-- | The marks of a test that is still to do or was skipped. The counts leave
-- it out, though its line can start with @not ok@.
tapUncounted :: [Text]
tapUncounted = [" # TODO", " # SKIP"]

-- | The failures of each run in the spec reporter's output. A run prints the
-- tree of its tests, and after @✖ failing tests:@ the list of their errors.
-- The tree of a later run stands after that list.
specFailures :: [Text] -> [[Failure]]
specFailures ls = zipWith runFailures (takeWhile (not . heading) ls : lists) lists
  where
    heading = (== "✖ failing tests:")
    lists = map snd (parts heading ls)

-- | The failures of one run, given the lines with its tree and its list of
-- errors: each @✖@ line in the tree, but for a test that is still to do,
-- with the error under the same line of the list, which leaves out a test
-- when only its subtests failed.
runFailures :: [Text] -> [Text] -> [Failure]
runFailures tree list =
  [ failureAt line (Map.findWithDefault [] (T.stripStart line) errors)
  | line <- tree
  , startsWith "✖ " line
  , not (stillToDo line)
  ]
  where
    -- the mark after a test's time says why it is still to do, or that it
    -- did not fail as it should, which is counted as failed
    stillToDo line = "ms) # " `T.isInfixOf` line && not (expectedFailure `T.isSuffixOf` line)
    errors =
      Map.fromList
        [ (title, takeWhile ("  " `T.isPrefixOf`) body)
        | (title, body) <- parts ("✖ " `T.isPrefixOf`) list
        ]
