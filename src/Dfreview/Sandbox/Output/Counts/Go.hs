-- | The lines of @go test@: one line for each test with @-v@, otherwise one
-- line for each package, and the lines that say a test skipped its work.
--
-- It reads these lines, among others:
--
-- * @=== RUN TestLogin@ starts a test's lines, and @=== CONT TestLogin@ or
--   @=== NAME TestLogin@ says that the lines that follow are its again.
-- * @--- PASS: TestLogin (0.00s)@, @--- FAIL: TestLogin (0.00s)@ and
--   @--- SKIP: TestLogin (0.00s)@ are one test's result. They count only
--   where @go test@ printed a @=== RUN@ line, because a run without @-v@
--   prints @--- FAIL@ lines alone, which would count the passes as zero.
-- * @ok  example.com/pkg  0.012s@, @ok  example.com/pkg  (cached)@ and
--   @FAIL example.com/pkg  0.004s@ are one package's result, counted only
--   where no test's own lines gave the run's counts. A package that failed
--   with no failed test, as when its @TestMain@ stopped it, counts beside
--   the tests as one failed test.
-- * @main_test.go:12: skipping: no ledger is reachable@ is a line a test
--   logged. When it says that the test skipped its work and the test then
--   passes, that pass is also counted as a printed skip.
--
-- The counts are what the log says. A project writes its own log, so a count
-- never decides that a run passed: the run's exit status decides that
-- elsewhere.
module Dfreview.Sandbox.Output.Counts.Go
  ( Go
  , goStart
  , goLine
  , goFinish
  , goFailedWhole
  , startedTest
  , goResultLine
  ) where

import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, capture, captures, matches, regex)
import Dfreview.Sandbox.Output.Counts.Skip (saysSkipped)
import Dfreview.Types.Check (TestCounts (..))

-- | What the go test lines have said so far: the tests' results, the
-- packages' results, whether a @=== RUN@ line was read, the test whose lines
-- these are, and the tests whose lines said they skipped but whose result has
-- not come.
data Go = Go
  { goTests :: TestCounts
  , goPackages :: TestCounts
  , goVerbose :: Bool
  , goTest :: Maybe Text
  , goSkipping :: Set Text
  , goSaid :: Int
  -- ^ Passes that printed that they skipped their work, summed.
  , goFailedBefore :: Int
  -- ^ The failed tests counted up to the last package that failed.
  , goWhole :: [Text]
  -- ^ The packages that failed with no failed test, the last one first.
  }

-- | No line has been read yet.
goStart :: Go
goStart =
  Go
    { goTests = zeroCounts
    , goPackages = zeroCounts
    , goVerbose = False
    , goTest = Nothing
    , goSkipping = Set.empty
    , goSaid = 0
    , goFailedBefore = 0
    , goWhole = []
    }

-- | Read one line.
goLine :: Go -> Text -> Go
goLine g l =
  let t = T.stripStart l
      counted
        | "=== RUN " `T.isPrefixOf` t = g{goVerbose = True}
        | "--- PASS: " `T.isPrefixOf` t = g{goTests = oneMorePassed (goTests g)}
        | "--- FAIL: " `T.isPrefixOf` t = g{goTests = oneMoreFailed (goTests g)}
        | "--- SKIP: " `T.isPrefixOf` t = g{goTests = oneMoreSkipped (goTests g)}
        | otherwise = g
      noted
        | "=== " `T.isPrefixOf` t = counted{goTest = startedTest t}
        | "--- " `T.isPrefixOf` t = resultCame counted t
        | Just test <- goTest counted
        , Set.size (goSkipping counted) < saidNames
        , saysSkipped l =
            counted{goSkipping = Set.insert test (goSkipping counted)}
        | otherwise = counted
   in packageLine noted l
  where
    -- a result deletes a test that said it skipped, and counts its pass if
    -- the test passed
    resultCame state text = case captures goResultLine text of
      Just (result : name : _) ->
        if Set.member name (goSkipping state) && result == "PASS"
          then state{goSkipping = Set.delete name (goSkipping state), goSaid = goSaid state + 1}
          else state{goSkipping = Set.delete name (goSkipping state)}
      _ -> state

-- | The test whose lines follow @=== RUN <name>@, @=== CONT <name>@ or
-- @=== NAME <name>@, and 'Nothing' for any other line, also for
-- @=== PAUSE <name>@.
startedTest :: Text -> Maybe Text
startedTest text = case captures goStartLine text of
  Just (kind : name : _) | kind /= "PAUSE" -> Just name
  _ -> Nothing

-- | A package's line, @ok  example.com/pkg  0.012s@ or @FAIL ... 0.004s@. A
-- package that failed with no failed test counts as one failed test too, and
-- is kept by its name.
packageLine :: Go -> Text -> Go
packageLine g l
  | "ok" `T.isPrefixOf` l && matches goPackageOk l = g{goPackages = oneMorePassed (goPackages g)}
  | "FAIL" `T.isPrefixOf` l
  , Just package <- capture goPackageFail l =
      let failed
            | testsFailed (goTests g) > goFailedBefore g = g
            | otherwise = g{goTests = oneMoreFailed (goTests g), goWhole = package : goWhole g}
       in failed{goPackages = oneMoreFailed (goPackages g), goFailedBefore = testsFailed (goTests failed)}
  | otherwise = g

-- | The run's counts: its tests' own lines where they gave counts, else its
-- packages' lines; and the passes that printed that they skipped their work.
goFinish :: Go -> (Maybe TestCounts, Int)
goFinish g
  | goVerbose g && total > 0 = (Just (goTests g), goSaid g)
  | testsPassed packages + testsFailed packages > 0 = (Just packages, 0)
  | otherwise = (Nothing, 0)
  where
    packages = goPackages g
    c = goTests g
    total = testsPassed c + testsFailed c + testsSkipped c

-- | The packages that failed with no failed test, as when their @TestMain@
-- stopped them, in the order printed.
goFailedWhole :: Go -> [Text]
goFailedWhole = reverse . goWhole

-- | The most tests whose printed skip is kept by name until their result
-- comes, so that a log that names a new test on every line costs a bounded
-- amount of memory. Past this many, a printed skip is not kept.
saidNames :: Int
saidNames = 200000

-- | A count with one more passed test.
oneMorePassed :: TestCounts -> TestCounts
oneMorePassed c = c{testsPassed = testsPassed c + 1}

-- | A count with one more failed test.
oneMoreFailed :: TestCounts -> TestCounts
oneMoreFailed c = c{testsFailed = testsFailed c + 1}

-- | A count with one more skipped test.
oneMoreSkipped :: TestCounts -> TestCounts
oneMoreSkipped c = c{testsSkipped = testsSkipped c + 1}

-- | A count with nothing counted.
zeroCounts :: TestCounts
zeroCounts = TestCounts{testsPassed = 0, testsFailed = 0, testsSkipped = 0, testsPrintedSkip = 0}

-- | @=== RUN <name>@ and its kindred.
goStartLine :: Regex
goStartLine = regex "^=== (RUN|CONT|NAME|PAUSE) +(\\S+)"

-- | @--- PASS: <name> (0.00s)@ and its kindred.
goResultLine :: Regex
goResultLine = regex "^--- (PASS|FAIL|SKIP): (\\S+)"

-- | A package that passed, and the time it took or the word that it was
-- cached.
goPackageOk :: Regex
goPackageOk = regex "^ok\\s+\\S+\\s+(?:[0-9.]+s|\\(cached\\))"

-- | A package that failed, by its name, with the time it took.
goPackageFail :: Regex
goPackageFail = regex "^FAIL\\s+(\\S+)\\s+[0-9.]+s$"
