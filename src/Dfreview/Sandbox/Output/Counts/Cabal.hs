-- | The test suites that Cabal runs: its own lines about each suite, and the
-- summary of hspec, tasty, HUnit or hedgehog that the suite prints between
-- them.
--
-- It reads these lines, among others:
--
-- * @Test suite spec: RUNNING...@ starts a suite's lines, and
--   @Test suite spec: PASS@ or the same with @FAIL@ or @ERROR@ ends them. A
--   suite that printed no summary counts as one test. One that failed with no
--   failed test in its summary, as when it crashed later, counts beside its
--   tests as one failed test.
-- * hspec: @4 examples, 1 failure, 1 pending@, where a pending example counts
--   as skipped.
-- * tasty: @All 2 tests passed (0.00s)@ and @1 out of 2 tests failed (0.00s)@.
-- * HUnit: @Cases: 2  Tried: 2  Errors: 0  Failures: 1@. The same line with
--   fewer cases tried comes before each test and is not read.
-- * hedgehog: @✗ 1 failed, 1 gave up, 2 succeeded.@, without the numbers that
--   are 0. A property that gave up on finding values to test counts as failed.
--
-- A summary outside a suite is not read, since the tests of another language
-- can print the same words.
--
-- The counts are what the log says. A project writes its own log, so a count
-- never decides that a run passed: the run's exit status decides that
-- elsewhere.
module Dfreview.Sandbox.Output.Counts.Cabal
  ( Cabal (cabalCounts)
  , cabalStart
  , cabalLine
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, capture, captures, regex)
import Dfreview.Sandbox.Output.Counts.Summary (Tally (..), addCounts, emptyCounts, numberOf, tallyStart)
import Dfreview.Types.Check (TestCounts (..))

-- | What the lines of Cabal's test suites have said so far.
data Cabal = Cabal
  { cabalCounts :: Maybe TestCounts
  -- ^ The tests of the suites that ended, or 'Nothing' when none did.
  , cabalSuite :: Maybe Tally
  -- ^ What the summaries of the suite whose lines these are have counted.
  }

-- | No line has been read yet.
cabalStart :: Cabal
cabalStart = Cabal{cabalCounts = Nothing, cabalSuite = Nothing}

-- | Read one line.
cabalLine :: Cabal -> Text -> Cabal
cabalLine c l = case cabalSuite c of
  _ | "Test suite " `T.isPrefixOf` l && ": RUNNING..." `T.isSuffixOf` l -> c{cabalSuite = Just tallyStart}
  Just suite
    | Just result <- capture suiteEnd l ->
        let tests = suiteTests (result == "PASS") suite
         in Cabal{cabalCounts = Just (maybe tests (addCounts tests) (cabalCounts c)), cabalSuite = Nothing}
    | Just tests <- summary l ->
        c{cabalSuite = Just Tally{tallyCounts = addCounts (tallyCounts suite) tests, tallySeen = True}}
  _ -> c

-- | The tests of a suite that ended, given whether it passed and what its
-- summaries counted.
suiteTests :: Bool -> Tally -> TestCounts
suiteTests passed suite
  | passed && not (tallySeen suite) = emptyCounts{testsPassed = 1}
  | not passed && testsFailed counts == 0 = counts{testsFailed = 1}
  | otherwise = counts
  where
    counts = tallyCounts suite

-- | The tests that a line counts, if it is a summary.
summary :: Text -> Maybe TestCounts
summary l
  | Just [total, failed, pending] <- numbers hspecLine = Just (outOf total emptyCounts{testsFailed = failed, testsSkipped = pending})
  | Just [total] <- numbers tastyPassed = Just (outOf total emptyCounts)
  | Just [failed, total] <- numbers tastyFailed = Just (outOf total emptyCounts{testsFailed = failed})
  | Just [total, errors, failures] <- numbers hunitLine = Just (outOf total emptyCounts{testsFailed = errors + failures})
  | Just [failed, gaveUp, passed] <- numbers hedgehogLine = Just emptyCounts{testsPassed = passed, testsFailed = failed + gaveUp}
  | otherwise = Nothing
  where
    numbers line = map numberOf <$> captures line l

-- | These counts with the rest of so many tests passed.
outOf :: Int -> TestCounts -> TestCounts
outOf total counts = counts{testsPassed = max 0 (total - testsFailed counts - testsSkipped counts)}

-- | Cabal's line after what a suite printed, and the suite's result, which is
-- @ERROR@ only for a suite of Cabal's own type @detailed-0.9@. The words stand
-- after the suite's own last line when that has no line end.
suiteEnd :: Regex
suiteEnd = regex "Test suite \\S+: (PASS|FAIL|ERROR)$"

-- | hspec's summary.
hspecLine :: Regex
hspecLine = regex "^([0-9]+) examples?, ([0-9]+) failures?(?:, ([0-9]+) pending)?$"

-- | tasty's summary when every test passed.
tastyPassed :: Regex
tastyPassed = regex "^All ([0-9]+) tests passed \\("

-- | tasty's summary when a test failed.
tastyFailed :: Regex
tastyFailed = regex "^([0-9]+) out of ([0-9]+) tests failed \\("

-- | HUnit's last line, which has tried every case.
hunitLine :: Regex
hunitLine = regex "^Cases: ([0-9]+)  Tried: \\1  Errors: ([0-9]+)  Failures: ([0-9]+)$"

-- | hedgehog's summary of a group of properties. It has at least one of the
-- three numbers.
hedgehogLine :: Regex
hedgehogLine = regex "^\\s*[✓✗⚐] (?=[0-9])(?:([0-9]+) failed)?(?:, )?(?:([0-9]+) gave up)?(?:, )?(?:([0-9]+) succeeded)?\\.$"
