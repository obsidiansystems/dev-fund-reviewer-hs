-- | What one run's output means: the counts of its test runner, the one
-- line of a failed log worth quoting, and the status the run's two phases
-- give.
--
-- The rule for the status is this. A run fails when the log shows that the
-- delivered code itself is at fault: its tests failed, or it did not
-- compile. A run is unverified when the test environment is at fault or
-- the cause cannot be told: a download that failed, a time limit, a tool
-- or a toolchain version the image lacks. What the review could not run is
-- never held against the delivery.
module Dfreview.Sandbox.Output
  ( PhaseOutcome (..)
  , testCounts
  , failLine
  , compileError
  , toolchainTooOld
  , buildExit
  , classify
  ) where

import Data.Char (digitToInt, isDigit, isSpace)
import Data.List (find)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, allCaptures, captures, matches, regex)
import Dfreview.Text (linesOf)
import Dfreview.Types.Check (Status (..), TestCounts (..))

-- | What one phase's container ended with.
data PhaseOutcome = PhaseOutcome
  { phaseExit :: Maybe Int
  , phaseTimedOut :: Bool
  , phaseLog :: Text
  , phaseRefused :: [Text]
  -- ^ Hosts the proxy refused, which the fetch phase names.
  }
  deriving stock (Eq, Show)

emptyCounts :: TestCounts
emptyCounts = TestCounts{testsPassed = 0, testsFailed = 0, testsSkipped = 0, testsPrintedSkip = 0}

addCounts :: TestCounts -> TestCounts -> TestCounts
addCounts a b =
  TestCounts
    { testsPassed = testsPassed a + testsPassed b
    , testsFailed = testsFailed a + testsFailed b
    , testsSkipped = testsSkipped a + testsSkipped b
    , testsPrintedSkip = testsPrintedSkip a + testsPrintedSkip b
    }

number :: Text -> Int
number t = if T.all isDigit t && not (T.null t) then T.foldl' step 0 t else 0
  where
    step total digit = total * 10 + digitToInt digit

-- | The summary lines of the common runners, summed: cargo, pytest,
-- node:test, jest and vitest, mocha, Go, Maven's surefire, Gradle and dpm.
-- 'Nothing' when the log has none, so no count is invented.
testCounts :: Text -> Maybe TestCounts
testCounts logText = case foldMap oneOf runners of
  [] -> Nothing
  parts -> Just (foldr addCounts emptyCounts parts)
  where
    oneOf f = case f logText of
      Just counts | testsPassed counts + testsFailed counts + testsSkipped counts > 0 -> [counts]
      _ -> []
    runners = [cargoCounts, pytestCounts, goCounts, jestCounts, mochaCounts, surefireCounts, gradleCounts, dpmCounts]

-- | The words a passing test printed that say it skipped its work.
saysSkipped :: Text -> Bool
saysSkipped line =
  any
    (`T.isInfixOf` T.toLower line)
    ["skip", "skipping", "skipped", "no node", "unavailable"]

-- | cargo: one line per test binary, @--show-output@ stdout per test, where
-- a passing test that printed that it skipped its work is counted too.
cargoCounts :: Text -> Maybe TestCounts
cargoCounts logText = go [] False False 0 (linesOf logText)
  where
    go acc _ _ _ [] = case acc of
      [] -> Nothing
      _ -> Just (foldr addCounts emptyCounts acc)
    go acc failures printing said (line : rest)
      | T.isInfixOf "test result: " line
      , (groups : _) <- allCaptures cargoSummary line =
          let passed = number (groups !!? 0 ?: "0")
              failed = number (groups !!? 1 ?: "0")
              ignored = number (groups !!? 2 ?: "0")
              binary =
                emptyCounts
                  { testsPassed = passed
                  , testsFailed = failed
                  , testsSkipped = ignored
                  , testsPrintedSkip = min said passed
                  }
           in go (binary : acc) False False 0 rest
      | line == "successes:" = go acc False False said rest
      | line == "failures:" = go acc True False said rest
      | T.isSuffixOf "stdout ----" line = go acc failures True said rest
      | printing, not failures, saysSkipped line = go acc failures printing (said + 1) rest
      | otherwise = go acc failures printing said rest

-- The group at an index, or none.
(!!?) :: [a] -> Int -> Maybe a
(!!?) xs n = case drop n xs of
  (x : _) -> Just x
  [] -> Nothing

(?:) :: Maybe Text -> Text -> Text
(?:) m d = fromMaybe d m
infixl 0 ?:

cargoSummary :: Regex
cargoSummary = regex "test result: (?:ok|FAILED)\\. (\\d+) passed; (\\d+) failed; (\\d+) ignored"

-- | pytest: its framed last line, @==== 2 failed, 10 passed, 1 skipped ====@.
pytestCounts :: Text -> Maybe TestCounts
pytestCounts logText = do
  line <- find (T.isPrefixOf "====") (linesOf logText)
  body <- captures (regex "^=+ (.*) =+$") (T.strip line)
  let framed = case body of
        (text : _) -> text
        [] -> ""
      pairs = concatMap (allCaptures (regex "(\\d+) (failed|passed|skipped|errors?|xfailed|xpassed)")) (linesOf framed)
  pure (foldr addPair emptyCounts pairs)
  where
    addPair [n, word] acc = case word of
      "passed" -> acc{testsPassed = testsPassed acc + number n}
      "xpassed" -> acc{testsPassed = testsPassed acc + number n}
      "failed" -> acc{testsFailed = testsFailed acc + number n}
      "error" -> acc{testsFailed = testsFailed acc + number n}
      "errors" -> acc{testsFailed = testsFailed acc + number n}
      _ -> acc{testsSkipped = testsSkipped acc + number n}
    addPair _ acc = acc

-- | Go with @-v@: one line per test; without it, one per package.
goCounts :: Text -> Maybe TestCounts
goCounts logText =
  case (mapMaybe goLine (linesOf logText), mapMaybe packageLine (linesOf logText)) of
    (lines_, _)
      | not (null lines_) -> Just (foldr addCounts emptyCounts lines_)
    (_, packages)
      | not (null packages) -> Just (foldr addCounts emptyCounts packages)
    _ -> Nothing
  where
    goLine line
      | T.isPrefixOf "--- PASS: " line = Just emptyCounts{testsPassed = 1}
      | T.isPrefixOf "--- FAIL: " line = Just emptyCounts{testsFailed = 1}
      | T.isPrefixOf "--- SKIP: " line = Just emptyCounts{testsSkipped = 1}
      | otherwise = Nothing
    packageLine line
      | T.isPrefixOf "ok  " line || T.isPrefixOf "ok\t" line = Just emptyCounts{testsPassed = 1}
      | T.isPrefixOf "FAIL" line, T.isSuffixOf "s" (T.takeWhileEnd (not . isSpace) line) = Just emptyCounts{testsFailed = 1}
      | otherwise = Nothing

-- | jest and vitest: @Tests: 1 failed, 2 skipped, 5 passed@.
jestCounts :: Text -> Maybe TestCounts
jestCounts logText = do
  line <- find (T.isPrefixOf "Tests") (linesOf logText)
  let pairs = concatMap (allCaptures (regex "(\\d+) (failed|passed|skipped|todo)")) (linesOf line)
  case pairs of
    [] -> Nothing
    _ -> pure (foldr addPair emptyCounts pairs)
  where
    addPair [n, word] acc = case word of
      "passed" -> acc{testsPassed = testsPassed acc + number n}
      "failed" -> acc{testsFailed = testsFailed acc + number n}
      _ -> acc{testsSkipped = testsSkipped acc + number n}
    addPair _ acc = acc

-- | mocha: @N passing, M failing, K pending@.
mochaCounts :: Text -> Maybe TestCounts
mochaCounts logText = do
  let pairs = concatMap (allCaptures (regex "^(\\d+) (passing|failing|pending)$")) (linesOf logText)
  case pairs of
    [] -> Nothing
    _ -> pure (foldr addPair emptyCounts pairs)
  where
    addPair [n, word] acc = case word of
      "passing" -> acc{testsPassed = testsPassed acc + number n}
      "failing" -> acc{testsFailed = testsFailed acc + number n}
      _ -> acc{testsSkipped = testsSkipped acc + number n}
    addPair _ acc = acc

-- | Maven's surefire: @Tests run: N, Failures: F, Errors: E, Skipped: S@.
surefireCounts :: Text -> Maybe TestCounts
surefireCounts logText = do
  let lines_ = concatMap (allCaptures (regex "Tests run: (\\d+), Failures: (\\d+), Errors: (\\d+), Skipped: (\\d+)")) (linesOf logText)
  case lines_ of
    [] -> Nothing
    _ -> pure (foldr addPair emptyCounts lines_)
  where
    addPair [run, failures, errors, skipped] _ =
      emptyCounts
        { testsPassed = max 0 (number run - number failures - number errors - number skipped)
        , testsFailed = number failures + number errors
        , testsSkipped = number skipped
        }
    addPair _ acc = acc

-- | Gradle: its task lines, @> Task :test@ with @PASSED@/@FAILED@, or the
-- build's own @N tests completed, F failed, S skipped@.
gradleCounts :: Text -> Maybe TestCounts
gradleCounts logText = case completed of
  Just counts -> Just counts
  Nothing -> case tasks of
    [] -> Nothing
    _ -> pure (foldr addCounts emptyCounts tasks)
  where
    completed = do
      line <- find (T.isInfixOf "tests completed") (linesOf logText)
      groups <- allCaptures (regex "(\\d+) tests completed(?:, (\\d+) failed)?(?:, (\\d+) skipped)?") line !!? 0
      case groups of
        [total, failed, skipped] ->
          Just
            emptyCounts
              { testsPassed = max 0 (number total - number failed - number skipped)
              , testsFailed = number failed
              , testsSkipped = number skipped
              }
        _ -> Nothing
    tasks = mapMaybe taskLine (linesOf logText)
    taskLine line
      | T.isSuffixOf "PASSED" line = Just emptyCounts{testsPassed = 1}
      | T.isSuffixOf "FAILED" line = Just emptyCounts{testsFailed = 1}
      | T.isSuffixOf "SKIPPED" line = Just emptyCounts{testsSkipped = 1}
      | otherwise = Nothing

-- | dpm: one @<file>.daml:<script>: ok@ line per Daml Script that passed.
dpmCounts :: Text -> Maybe TestCounts
dpmCounts logText = case lines_ of
  [] -> Nothing
  _ -> pure (foldr addCounts emptyCounts lines_)
  where
    lines_ = mapMaybe scriptLine (linesOf logText)
    scriptLine line
      | T.isInfixOf ".daml:" line && T.isInfixOf ": ok" line = Just emptyCounts{testsPassed = 1}
      | T.isInfixOf ".daml:" line && T.isInfixOf ": failed" line = Just emptyCounts{testsFailed = 1}
      | otherwise = Nothing

-- | The lines a run's harness printed, which never count as a failure.
noise :: Text -> Bool
noise line =
  T.isPrefixOf "[dfreview]" line
    || T.isPrefixOf "SHA=" line
    || T.all isSpace line

-- | The one line of a failed log most worth quoting: the last error line of
-- the main command's own output, at most 200 characters. A runner's own
-- summary says only that something failed, so the line naming the failed
-- test or the compile error is preferred over it.
failLine :: Text -> Text
failLine logText = T.take 200 chosen
  where
    lines_ = filter (not . noise) (linesOf logText)
    errorish l = matches (regex "(?i)\\b(?:error|failed|exception|fatal)\\b") l
    summaryLine l =
      matches
        (regex "(?i)^(?:test result:|tests:|tests run:|[0-9]+ (?:passed|failed|passing|failing)|=+\\s|> Task )")
        (T.stripStart l)
    ownLines = filter (not . summaryLine) lines_
    chosen = case [l | l <- ownLines, errorish l] of
      [] -> case reverse ownLines of
        (lastLine : _) -> lastLine
        [] -> "no output"
      found -> case reverse found of
        (lastLine : _) -> lastLine
        [] -> "no output"

-- | The first line where a compiler rejects the project's own source:
-- Rust, TypeScript, Java, Kotlin, Scala, Go, Daml and Python.
compileError :: Text -> Maybe Text
compileError logText = find (\line -> any (`matches` line) patterns) (filter (not . noise) (linesOf logText))
  where
    patterns =
      [ regex "\\berror\\[E\\d+\\]"
      , regex "\\berror: could not compile\\b"
      , regex "\\berror TS\\d+\\b"
      , regex "\\.(?:java|kt|scala):\\[\\d+,\\d+\\] "
      , regex "\\.(?:java|kt|scala):\\d+:(?: error:|\\d+:? )"
      , regex "^\\S+\\.go:\\d+:\\d+: "
      , regex "^\\s*Severity:\\s+DsError\\b"
      , regex "^\\s*(?:SyntaxError|IndentationError): "
      ]

-- | A line that says the project needs a newer compiler or runtime than
-- the test environment's image has. The errors that follow are then the
-- image's shortfall, not the delivery's.
toolchainTooOld :: Text -> Maybe Text
toolchainTooOld logText = find (\line -> any (`matches` line) patterns) (linesOf logText)
  where
    patterns =
      [ regex "requires rustc \\d|rustc [\\d.]+ is not supported"
      , regex "invalid (?:source|target) release|Unsupported class file major version|release version \\d+ not supported"
      , regex "go\\.mod requires go >= |requires go1\\.\\d+"
      , regex "The engine \"node\" is incompatible|Unsupported engine"
      , regex "(?i)sdk version \\S+ is not installed"
      ]

-- | The exit code of a project's build step, when the planned command
-- printed it between the build and the tests (see
-- "Dfreview.Sandbox.Plan.Node"). The tests run whatever the build did, so
-- the command's own exit code does not show a failed build.
buildExit :: Text -> Maybe Int
buildExit logText = case reverse [code | Just [code] <- map (captures marker) (linesOf logText)] of
  code : _ -> Just (number code)
  [] -> Nothing
  where
    marker = regex "^\\[dfreview\\] build exited (\\d+)\\s*$"

-- | The status of one run, from its two phases, and one sentence that
-- says why. The module's header states the rule.
classify
  :: PhaseOutcome
  -- ^ The fetch phase.
  -> Maybe PhaseOutcome
  -- ^ The test phase, when the fetch got as far as one.
  -> (Status, Text)
classify fetch test = case test of
  Nothing
    -- phase 1 worked and the plan has no phase 2; a host refused along the
    -- way did not stop it
    | phaseExit fetch == Just 0 && not (phaseTimedOut fetch) ->
        (Pass, "the dependencies were downloaded; the project has no build or test command that the review runs")
    | otherwise -> unverifiedOf fetch "its dependencies could not be fetched"
  Just outcome
    | phaseTimedOut outcome -> (Unverified, "the run reached its time limit before it ended")
    | phaseExit outcome == Just 127 -> (Unverified, "the test environment's image does not have a tool the run needs")
    | oomKilled outcome -> (Unverified, "the run was stopped when it used all the memory one container has")
    | failedTests > 0 -> (Fail, "the project's own tests failed: " <> failLine logText)
    | Just line <- toolchainTooOld logText
    , not cleanExit ->
        (Unverified, "the project needs a newer toolchain than the test environment has: " <> T.take 200 (T.strip line))
    | Just line <- compileError logText
    , not cleanExit ->
        (Fail, "the delivered code did not compile: " <> T.take 200 (T.strip line))
    | cleanExit -> passed
    | phaseExit outcome == Just 0 ->
        (Unverified, "the project's build step did not end cleanly, for a reason the log does not show: " <> failLine logText)
    | otherwise ->
        (Unverified, "the run's command did not end cleanly, for a reason the log does not show: " <> failLine logText)
    where
      logText = phaseLog outcome
      counts = testCounts logText
      failedTests = maybe 0 testsFailed counts
      -- the command ended with 0, and so did its build step when it had one
      cleanExit = phaseExit outcome == Just 0 && maybe True (== 0) (buildExit logText)
      passed = case counts of
        Just c ->
          ( Pass
          , "the project's own tests passed: "
              <> T.pack (show (testsPassed c))
              <> " passed, "
              <> T.pack (show (testsPrintedSkip c))
              <> " of them printed that they skipped their work"
          )
        Nothing -> (Pass, "the project's own command exited 0")

-- | Whether the container was killed for its memory, which its log or its
-- exit shows.
oomKilled :: PhaseOutcome -> Bool
oomKilled outcome =
  phaseExit outcome `elem` [Just 137, Just 134]
    || matches (regex "(?i)out of memory|oom-kill|killed process") (phaseLog outcome)

-- | The words of a fetch that failed: what the run could not do, never a
-- finding against the delivery.
unverifiedOf :: PhaseOutcome -> Text -> (Status, Text)
unverifiedOf fetch why
  | phaseTimedOut fetch = (Unverified, "the fetch of the dependencies reached its time limit")
  | not (null (phaseRefused fetch)) =
      ( Unverified
      , "the fetch needed "
          <> T.intercalate ", " (phaseRefused fetch)
          <> ", which is not an approved package source"
      )
  | phaseExit fetch == Just 127 =
      (Unverified, "the test environment's image does not have a tool the fetch needs")
  | oomKilled fetch = (Unverified, "the fetch was stopped when it used all the memory one container has")
  | otherwise = (Unverified, "the fetch failed, so " <> why <> ": " <> failLine (phaseLog fetch))
