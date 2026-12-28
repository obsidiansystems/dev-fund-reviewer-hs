-- | cargo's summary lines: one @test result@ line for each test binary, and
-- the @successes:@ section in which a passing test that printed that it
-- skipped its work appears.
--
-- It reads these lines, among others:
--
-- * @test result: ok. 2 passed; 0 failed; 1 ignored@ is one binary's
--   summary, and the summaries of all binaries are added.
-- * @successes:@ begins the section of the passing tests' output, and
--   @failures:@ or @running 3 tests@ ends it.
-- * @---- a::needs_a_node stdout ----@ begins one test's output. When that
--   output says that the test skipped its work, the test's pass also counts
--   as a printed skip.
--
-- The counts are what the log says. A project writes its own log, so a count
-- never decides that a run passed: the run's exit status decides that
-- elsewhere.
module Dfreview.Sandbox.Output.Counts.Cargo
  ( Cargo (cargoTally, cargoSaidTotal, cargoSeen)
  , cargoStart
  , cargoLine
  , outputTest
  ) where

import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, allCaptures, matches, regex)
import Dfreview.Sandbox.Output.Counts.Skip (saysSkipped)
import Dfreview.Sandbox.Output.Counts.Summary (addCounts, emptyCounts, numberOf)
import Dfreview.Types.Check (TestCounts (..))

-- | cargo's counts, and what its @successes:@ section has said about printed
-- skips.
data Cargo = Cargo
  { cargoTally :: TestCounts
  -- ^ What the binary summaries counted.
  , cargoSaidTotal :: Int
  -- ^ Passes that printed that they skipped their work, over all binaries.
  , cargoBinarySaid :: Int
  -- ^ The same for the binary whose summary has not come yet.
  , cargoSuccesses :: Bool
  -- ^ Whether the lines are in the @successes:@ section.
  , cargoShown :: Maybe Bool
  -- ^ Whether the current test's output has been read: 'Nothing' outside a
  -- test's output, 'Just' 'False' inside one, 'Just' 'True' once it said it
  -- skipped.
  , cargoSeen :: Bool
  -- ^ Whether a binary summary has been read.
  }

-- | cargo's count before its first line.
cargoStart :: Cargo
cargoStart =
  Cargo
    { cargoTally = emptyCounts
    , cargoSaidTotal = 0
    , cargoBinarySaid = 0
    , cargoSuccesses = False
    , cargoShown = Nothing
    , cargoSeen = False
    }

-- | cargo's line for one test binary, and its @successes:@ section, where a
-- passing test that printed that it skipped its work is counted.
cargoLine :: Cargo -> Text -> Cargo
cargoLine c l
  | l == "successes:" = results{cargoSuccesses = True, cargoShown = Nothing}
  | l == "failures:" || matches runningTests l =
      results
        { cargoSuccesses = False
        , cargoShown = Nothing
        , cargoBinarySaid = if l == "failures:" then cargoBinarySaid results else 0
        }
  | cargoSuccesses results && isJust (outputTest l) =
      results{cargoShown = Just False}
  | cargoShown results == Just False && saysSkipped l =
      results{cargoShown = Just True, cargoBinarySaid = cargoBinarySaid results + 1}
  | otherwise = results
  where
    results = foldl' cargoResult c (allCaptures cargoResultLine l)

-- | The test whose output a line starts, as @---- <test> stdout ----@ does.
outputTest :: Text -> Maybe Text
outputTest l = T.stripPrefix "---- " l >>= T.stripSuffix " stdout ----"

-- | One @test result@ line of cargo added to its count.
cargoResult :: Cargo -> [Text] -> Cargo
cargoResult c (passed : failed : skipped : _) =
  c
    { cargoTally =
        addCounts
          (cargoTally c)
          emptyCounts
            { testsPassed = numberOf passed
            , testsFailed = numberOf failed
            , testsSkipped = numberOf skipped
            }
    , cargoSaidTotal = cargoSaidTotal c + min (cargoBinarySaid c) (numberOf passed)
    , cargoBinarySaid = 0
    , cargoSuccesses = False
    , cargoShown = Nothing
    , cargoSeen = True
    }
cargoResult c _ = c

-- | @test result: (ok|FAILED). N passed; M failed; K ignored@.
cargoResultLine :: Regex
cargoResultLine = regex "test result: (?:ok|FAILED)\\. ([0-9]+) passed; ([0-9]+) failed; ([0-9]+) ignored"

-- | cargo's @running N tests@ line.
runningTests :: Regex
runningTests = regex "^running [0-9]+ tests?$"
