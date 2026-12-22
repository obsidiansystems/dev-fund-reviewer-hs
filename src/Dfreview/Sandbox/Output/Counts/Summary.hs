-- | The runners whose summary is a line of words with numbers before them:
-- pytest, node:test, jest, vitest and mocha.
--
-- It reads these lines, among others:
--
-- * pytest: the framed last line @==== 1 failed, 10 passed, 1 skipped in
--   1.20s ====@, where a deselected test counts as skipped.
-- * node:test: @# pass 3@ and its kindred under TAP, @ℹ pass 3@ and its
--   kindred under the spec reporter; a cancelled test counts as failed and a
--   todo test as skipped.
-- * jest and vitest: @Tests:  1 failed, 2 skipped, 5 passed, 8 total@ and
--   @Tests  1 failed | 5 passed (6)@.
-- * mocha: @5 passing@, @1 failing@ and @2 pending@, one line each.
--
-- The counts are what the log says. A project writes its own log, so a count
-- never decides that a run passed: the run's exit status decides that
-- elsewhere.
module Dfreview.Sandbox.Output.Counts.Summary
  ( Tally (..)
  , tallyStart
  , pytestLine
  , framed
  , nodeLine
  , jestLine
  , mochaLine
  , emptyCounts
  , addCounts
  , numberOf
  ) where

import Data.Char (isDigit, isSpace)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, allCaptures, captures, matches, regex)
import Dfreview.Types.Check (TestCounts (..))

-- | A runner's counts and whether the log had its summary line.
data Tally = Tally
  { tallyCounts :: TestCounts
  -- ^ The runner's counts.
  , tallySeen :: Bool
  -- ^ Whether the log had the runner's summary line.
  }

-- | A tally that has not seen its summary line.
tallyStart :: Tally
tallyStart = Tally{tallyCounts = emptyCounts, tallySeen = False}

-- | pytest's framed last line, @==== 2 failed, 10 passed, 1 skipped in
-- 1.20s ====@: the frame and the time by their places, then the pairs.
pytestLine :: Tally -> Text -> Tally
pytestLine st l = case T.uncons l of
  Just ('=', _)
    | Just framedLine <- framed l
    , Just (before, after) <- breakAtLast " in " (trimParenthesis framedLine)
    , matches timeOnly after
    , matches anyPytestPair before ->
        st
          { tallyCounts = foldl' addPytestPair (tallyCounts st) (allCaptures pytestPairLine before)
          , tallySeen = True
          }
  _ -> st

-- | The words of a line that pytest frames with @=@, as @==== FAILURES ====@
-- has @FAILURES@; 'Nothing' for any other line.
framed :: Text -> Maybe Text
framed t
  | T.length t < 5 || not ("=" `T.isPrefixOf` t) || not ("=" `T.isSuffixOf` t) = Nothing
  | otherwise =
      let inner = T.dropWhileEnd (== '=') (T.dropWhile (== '=') t)
       in case (T.uncons inner, T.unsnoc inner) of
            (Just (' ', _), Just (_, ' ')) | T.length inner >= 3 -> Just (T.drop 1 (T.dropEnd 1 inner))
            _ -> Nothing

-- | A body with a trailing parenthesis removed, as @5 passed (6)@ has
-- @(6)@ removed; a parenthesis that holds another one is kept.
trimParenthesis :: Text -> Text
trimParenthesis body
  | T.isSuffixOf ")" body
  , (before, after) <- T.breakOnEnd " (" body
  , not (T.null before)
  , not (")" `T.isInfixOf` T.dropEnd 1 after) =
      T.dropEnd 2 before
  | otherwise = body

-- | The text before and after the last occurrence of a needle, or 'Nothing'
-- when the text has none.
breakAtLast :: Text -> Text -> Maybe (Text, Text)
breakAtLast needle text =
  let (before, after) = T.breakOnEnd needle text
   in if T.null before then Nothing else Just (before, after)

-- | Add one @N word@ pair of pytest's line.
addPytestPair :: TestCounts -> [Text] -> TestCounts
addPytestPair c (count : word : _) = case word of
  "passed" -> c{testsPassed = testsPassed c + n}
  "xpassed" -> c{testsPassed = testsPassed c + n}
  "failed" -> c{testsFailed = testsFailed c + n}
  "xfailed" -> c{testsSkipped = testsSkipped c + n}
  "deselected" -> c{testsSkipped = testsSkipped c + n}
  _ | "error" `T.isPrefixOf` word -> c{testsFailed = testsFailed c + n}
  _ -> c{testsSkipped = testsSkipped c + n}
  where
    n = numberOf count
addPytestPair c _ = c

-- | node:test's summary, the same words under TAP (@# pass 3@) and under
-- the spec reporter (@ℹ pass 3@).
nodeLine :: Text -> Tally -> Text -> Tally
nodeLine mark st l
  | T.take 1 l == mark
  , Just (word : count : _) <- captures nodeLinePattern l =
      st
        { tallyCounts = addNodeWord word (numberOf count) (tallyCounts st)
        , tallySeen = tallySeen st || word == "pass"
        }
  | otherwise = st

-- | Add node:test's word for one kind of result; a cancelled test counts as
-- failed, and a todo test as skipped.
addNodeWord :: Text -> Int -> TestCounts -> TestCounts
addNodeWord word n c = case word of
  "pass" -> c{testsPassed = testsPassed c + n}
  "fail" -> c{testsFailed = testsFailed c + n}
  "cancelled" -> c{testsFailed = testsFailed c + n}
  "skipped" -> c{testsSkipped = testsSkipped c + n}
  "todo" -> c{testsSkipped = testsSkipped c + n}
  _ -> c

-- | jest's and vitest's totals line.
jestLine :: Tally -> Text -> Tally
jestLine st l =
  let t = T.stripStart l
      afterTests = T.drop 5 t
      rest = case T.uncons afterTests of
        Just (':', more) -> more
        _ -> afterTests
   in if "Tests" `T.isPrefixOf` t
        && maybe False (isSpace . fst) (T.uncons rest)
        && matches anyJestPair rest
        then
          st
            { tallyCounts = foldl' addJestPair (tallyCounts st) (allCaptures jestPairLine rest)
            , tallySeen = True
            }
        else st

-- | Add one @N word@ pair of jest's line.
addJestPair :: TestCounts -> [Text] -> TestCounts
addJestPair c (count : word : _) = case word of
  "passed" -> c{testsPassed = testsPassed c + n}
  "failed" -> c{testsFailed = testsFailed c + n}
  _ -> c{testsSkipped = testsSkipped c + n}
  where
    n = numberOf count
addJestPair c _ = c

-- | mocha's @N passing@, @N failing@ and @N pending@ lines.
mochaLine :: Tally -> Text -> Tally
mochaLine st l =
  let t = T.stripStart l
   in case T.uncons t of
        Just (c, _)
          | isDigit c
          , Just (count : word : _) <- captures mochaLinePattern t ->
              st
                { tallyCounts = addMochaWord word (numberOf count) (tallyCounts st)
                , tallySeen = tallySeen st || word == "passing"
                }
        _ -> st

-- | Add mocha's word for one kind of result.
addMochaWord :: Text -> Int -> TestCounts -> TestCounts
addMochaWord word n c = case word of
  "passing" -> c{testsPassed = testsPassed c + n}
  "failing" -> c{testsFailed = testsFailed c + n}
  _ -> c{testsSkipped = testsSkipped c + n}

-- | A count with another count added to it.
addCounts :: TestCounts -> TestCounts -> TestCounts
addCounts a b =
  TestCounts
    { testsPassed = testsPassed a + testsPassed b
    , testsFailed = testsFailed a + testsFailed b
    , testsSkipped = testsSkipped a + testsSkipped b
    , testsPrintedSkip = testsPrintedSkip a + testsPrintedSkip b
    }

-- | A count with nothing counted.
emptyCounts :: TestCounts
emptyCounts = TestCounts{testsPassed = 0, testsFailed = 0, testsSkipped = 0, testsPrintedSkip = 0}

-- | The number a run of digits names, and 0 for a text that is not one.
numberOf :: Text -> Int
numberOf t
  | T.null t || not (T.all isDigit t) = 0
  | otherwise = T.foldl' addDigit 0 t
  where
    addDigit total digit = total * 10 + (fromEnum digit - fromEnum '0')

-- | A line that ends with the time that pytest's last line took.
timeOnly :: Regex
timeOnly = regex "^[0-9.]+s$"

-- | A pair of pytest's line, as @10 passed@, which a digit may not precede.
pytestPairLine :: Regex
pytestPairLine = regex "(?<![0-9])([0-9]+) (passed|failed|skipped|errors?|xfailed|xpassed|deselected)\\b"

-- | Whether pytest's line holds a pair.
anyPytestPair :: Regex
anyPytestPair = regex "[0-9] (?:passed|failed|skipped|errors?|xfailed|xpassed)"

-- | node:test's line for one kind of result.
nodeLinePattern :: Regex
nodeLinePattern = regex "^[#ℹ] (pass|fail|cancelled|skipped|todo) ([0-9]+)$"

-- | A pair of jest's line.
jestPairLine :: Regex
jestPairLine = regex "(?<![0-9])([0-9]+) (passed|failed|skipped|todo)\\b"

-- | Whether jest's line holds a pair.
anyJestPair :: Regex
anyJestPair = regex "[0-9] (?:passed|failed|skipped|todo)"

-- | mocha's line for one kind of result.
mochaLinePattern :: Regex
mochaLinePattern = regex "^([0-9]+) (passing|failing|pending)\\b"
