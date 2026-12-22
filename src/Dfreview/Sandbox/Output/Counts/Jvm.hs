-- | The lines of the JVM build tools: Maven's surefire totals, sbt's project
-- totals, and Gradle's line for each test with its tasks, retries and bounds.
--
-- It reads these lines, among others:
--
-- * @Tests run: 12, Failures: 1, Errors: 0, Skipped: 2@, also behind
--   @[INFO] @, is one surefire or failsafe module's totals.
-- * @[info] Passed: Total 12, Failed 1, Errors 0, Passed 11, Skipped 1@ is
--   one sbt project's totals.
-- * @> Task :test@ names the Gradle task whose lines follow, and
--   @LedgerTest > submits(int) > [1] 5 PASSED@ is one test's result there.
-- * @12 tests completed, 1 failed, 2 skipped@ is a Gradle task's own total.
-- * @[dfreview] the test task :test retries a test that fails: each of its
--   tests counts by its last run@ makes its tests count by their last result.
--
-- The counts are what the log says. A project writes its own log, so a count
-- never decides that a run passed: the run's exit status decides that
-- elsewhere.
module Dfreview.Sandbox.Output.Counts.Jvm
  ( Jvm
  , jvmStart
  , jvmLine
  , jvmCounts
  , failedGradleTest
  ) where

import Data.Char (isSpace)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, allMatches, captures, regex)
import Dfreview.Sandbox.Output.Counts.Summary (addCounts, emptyCounts, numberOf)
import Dfreview.Types.Check (TestCounts (..))

-- | What the JVM tools' lines have said so far.
data Jvm = Jvm
  { jvmSurefire :: TestCounts
  , jvmSbt :: TestCounts
  , jvmSeenSurefire :: Bool
  , jvmSeenSbt :: Bool
  , jvmSeenGradle :: Bool
  , jvmTasks :: Map Text Task
  , jvmRetrying :: Set Text
  , jvmTask :: Text
  -- ^ The Gradle task whose lines these are.
  , jvmNames :: Int
  -- ^ How many tests have been kept by name so far.
  }

-- | One Gradle task's lines: results, last results, the lines past the bound,
-- and its own total line.
data Task = Task
  { taskLines :: TestCounts
  , taskLast :: Map Text TestResult
  , taskMore :: TestCounts
  , taskOwn :: Maybe TestCounts
  }

-- | One test's result, which decides the count that a task's last run adds.
data TestResult = ResultPassed | ResultFailed | ResultSkipped

-- | No line has been read yet.
jvmStart :: Jvm
jvmStart = Jvm emptyCounts emptyCounts False False False Map.empty Set.empty "" 0

-- | Read one line.
jvmLine :: Jvm -> Text -> Jvm
jvmLine j raw =
  let l = if T.isSuffixOf "\r" raw then T.dropEnd 1 raw else raw
      seen = projectLine (surefireLine j l) l
   in case () of
        _
          | "> Task " `T.isPrefixOf` l -> seen{jvmTask = taskName l}
          | isRetryLine l -> seen{jvmRetrying = rememberRetry (jvmRetrying seen) l}
          | gradleTestLine l -> gradleResult seen l
          | startsWithDigit l -> gradleOwn seen l
          | otherwise -> seen

-- | A surefire or failsafe module's totals.
surefireLine :: Jvm -> Text -> Jvm
surefireLine j l
  | "Tests run: " `T.isInfixOf` l
  , Just (run : failures : errors : skipped : _) <- captures surefireLinePattern l =
      j
        { jvmSurefire =
            addCounts
              (jvmSurefire j)
              emptyCounts
                { testsPassed = max 0 (numberOf run - numberOf failures - numberOf errors - numberOf skipped)
                , testsFailed = numberOf failures + numberOf errors
                , testsSkipped = numberOf skipped
                }
        , jvmSeenSurefire = True
        }
  | otherwise = j

-- | One sbt project's totals.
projectLine :: Jvm -> Text -> Jvm
projectLine j l
  | "[" `T.isPrefixOf` l
  , ": Total " `T.isInfixOf` l
  , Just (failed : errors : passed : rest : _) <- captures sbtLinePattern l =
      j
        { jvmSbt =
            addCounts
              (jvmSbt j)
              emptyCounts
                { testsPassed = numberOf passed
                , testsFailed = numberOf failed + numberOf errors
                , testsSkipped = sum [numberOf n | n <- allMatches digitsPattern rest]
                }
        , jvmSeenSbt = True
        }
  | otherwise = j

-- | One line of a Gradle test's result, @<class> > <method> > [n] <result>@.
gradleResult :: Jvm -> Text -> Jvm
gradleResult j l = case resultSuffix l of
  Nothing -> j
  Just (result, suffix) ->
    let (key, task) = taskAt j (jvmTask j)
        name = T.dropEnd (T.length suffix) l
        known = Map.member name (taskLast task)
        (lastMap, more, names)
          | known = (Map.insert name result (taskLast task), taskMore task, jvmNames j)
          | jvmNames j < gradleNames = (Map.insert name result (taskLast task), taskMore task, jvmNames j + 1)
          | otherwise = (taskLast task, bump (taskMore task) result, jvmNames j)
        task' = task{taskLines = bump (taskLines task) result, taskLast = lastMap, taskMore = more}
     in j{jvmTasks = Map.insert key task' (jvmTasks j), jvmNames = names, jvmSeenGradle = True}

-- | A Gradle task's own total, @12 tests completed, 1 failed, 2 skipped@.
gradleOwn :: Jvm -> Text -> Jvm
gradleOwn j l = case captures gradleOwnPattern l of
  Just (total : failed : skipped : _) ->
    let (key, task) = taskAt j (jvmTask j)
        own = fromMaybe emptyCounts (taskOwn task)
        added =
          emptyCounts
            { testsPassed = max 0 (numberOf total - numberOf failed - numberOf skipped)
            , testsFailed = numberOf failed
            , testsSkipped = numberOf skipped
            }
     in j{jvmTasks = Map.insert key task{taskOwn = Just (addCounts own added)} (jvmTasks j), jvmSeenGradle = True}
  _ -> j

-- | The run's counts from the tools that the log showed, or 'Nothing' when
-- it showed none of them.
jvmCounts :: Jvm -> Maybe TestCounts
jvmCounts j
  | not (jvmSeenSurefire j || jvmSeenSbt j || jvmSeenGradle j) = Nothing
  | otherwise = Just (foldl' applyTask base (Map.toList (jvmTasks j)))
  where
    base =
      addCounts
        (if jvmSeenSurefire j then jvmSurefire j else emptyCounts)
        (if jvmSeenSbt j then jvmSbt j else emptyCounts)
    applyTask total (name, task)
      | Set.member name (jvmRetrying j) =
          addCounts (foldl' bump total (Map.elems (taskLast task))) (taskMore task)
      | let counts = taskLines task
      , testsPassed counts + testsFailed counts + testsSkipped counts > 0 =
          let counted = addCounts total counts
              extra = max 0 (maybe 0 testsFailed (taskOwn task) - testsFailed counts)
           in counted{testsFailed = testsFailed counted + extra}
      | Just own <- taskOwn task = addCounts total own
      | otherwise = total

-- | The task's state, under a name that no other task's header gives once the
-- map holds its full bound of tasks.
taskAt :: Jvm -> Text -> (Text, Task)
taskAt j name =
  let key = if Map.member name (jvmTasks j) || Map.size (jvmTasks j) < gradleTasks then name else "\n"
   in (key, Map.findWithDefault emptyTask key (jvmTasks j))

-- | A task that has not read a line yet.
emptyTask :: Task
emptyTask = Task emptyCounts Map.empty emptyCounts Nothing

-- | The suffix that states a test's result, and the result itself.
resultSuffix :: Text -> Maybe (TestResult, Text)
resultSuffix l
  | " PASSED" `T.isSuffixOf` l = Just (ResultPassed, " PASSED")
  | " FAILED" `T.isSuffixOf` l = Just (ResultFailed, " FAILED")
  | " SKIPPED" `T.isSuffixOf` l = Just (ResultSkipped, " SKIPPED")
  | otherwise = Nothing

-- | The third word of @> Task :test@, which is the task's name.
taskName :: Text -> Text
taskName l = case drop 2 (T.splitOn " " l) of
  (name : _) -> name
  [] -> ""

-- | Whether the line says that a Gradle test failed, as
-- @LedgerTest > submits() FAILED@ does.
failedGradleTest :: Text -> Bool
failedGradleTest l = case resultSuffix l of
  Just (ResultFailed, _) -> gradleTestLine l
  _ -> False

-- | Whether the line names a Gradle test, with its result or with an output
-- of its own after it.
gradleTestLine :: Text -> Bool
gradleTestLine l = not (indentedOrTask l) && " > " `T.isInfixOf` l

-- | Whether the line begins with a blank or with @>@, which a test's own
-- output and a task's header do; neither is a test's result line.
indentedOrTask :: Text -> Bool
indentedOrTask l = maybe False (\(c, _) -> isSpace c || c == '>') (T.uncons l)

-- | Whether the line begins with a digit, as a task's own total does.
startsWithDigit :: Text -> Bool
startsWithDigit l = maybe False (\(c, _) -> c >= '0' && c <= '9') (T.uncons l)

-- | The start and the end of the line that says that a Gradle task retries a
-- test.
retrySaid :: Text
retrySaid = "[dfreview] the test task "

retryGoes :: Text
retryGoes = " retries a test that fails: each of its tests counts by its last run"

-- | Whether the line says that a Gradle task retries.
isRetryLine :: Text -> Bool
isRetryLine l =
  T.length l > T.length retrySaid + T.length retryGoes
    && retrySaid `T.isPrefixOf` l
    && retryGoes `T.isSuffixOf` l

-- | The task names that retry, kept up to the bound on tasks.
rememberRetry :: Set Text -> Text -> Set Text
rememberRetry retrying l
  | Set.size retrying < gradleTasks = Set.insert name retrying
  | otherwise = retrying
  where
    name = T.dropEnd (T.length retryGoes) (T.drop (T.length retrySaid) l)

-- | The most Gradle tests kept by name for their last runs, so that a log
-- that names a new test on every line costs a bounded amount of memory. Past
-- this many, a line counts by itself.
gradleNames :: Int
gradleNames = 200000

-- | The most Gradle tasks told apart, so that a log that names a new task on
-- every line costs a bounded amount of memory. Past this many, the lines of
-- any other task count together.
gradleTasks :: Int
gradleTasks = 10000

-- | One test's result added to a count.
bump :: TestCounts -> TestResult -> TestCounts
bump c result = case result of
  ResultPassed -> c{testsPassed = testsPassed c + 1}
  ResultFailed -> c{testsFailed = testsFailed c + 1}
  ResultSkipped -> c{testsSkipped = testsSkipped c + 1}

-- | A surefire or failsafe module's totals.
surefireLinePattern :: Regex
surefireLinePattern = regex "^(?:\\[(?:INFO|WARNING|ERROR)\\] )?Tests run: ([0-9]+), Failures: ([0-9]+), Errors: ([0-9]+), Skipped: ([0-9]+)(?:, Flakes: [0-9]+)?$"

-- | An sbt project's totals.
sbtLinePattern :: Regex
sbtLinePattern = regex "^\\[(?:info|warn|error)\\] (?:Passed|Failed|Error): Total [0-9]+, Failed ([0-9]+), Errors ([0-9]+), Passed ([0-9]+)((?:, (?:Skipped|Ignored|Canceled|Pending) [0-9]+)*)$"

-- | A Gradle task's own total.
gradleOwnPattern :: Regex
gradleOwnPattern = regex "^([0-9]+) tests? completed(?:, ([0-9]+) failed)?(?:, ([0-9]+) skipped)?$"

-- | A run of digits.
digitsPattern :: Regex
digitsPattern = regex "[0-9]+"
