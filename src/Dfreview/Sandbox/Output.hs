-- | What one run's output means: the counts of its test runner, the one
-- line of a failed log worth quoting, and the status the run's two phases
-- give.
--
-- The rule for the status is this. A run fails when the log shows that the
-- delivered code itself is at fault: its tests failed, or it did not
-- compile. A run is unverified when the test environment is at fault or
-- the cause cannot be told: a download that failed, a time or a memory
-- limit, a tool or a toolchain version the image lacks. What the review
-- could not run is never held against the delivery.
module Dfreview.Sandbox.Output
  ( PhaseOutcome (..)
  , failLine
  , dockerError
  , cleanExit
  , classify
  , notStarted
  ) where

import Control.Monad (guard)
import Data.Char (digitToInt, isSpace)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, captures, matches, regex, regexI)
import Dfreview.Sandbox.Output.Counts (clean, testCounts)
import Dfreview.Text (linesOf)
import Dfreview.Types.Check (Status (..), TestCounts (..))

-- | What one phase's container ended with.
data PhaseOutcome = PhaseOutcome
  { phaseExit :: Maybe Int
  , phaseTimedOut :: Bool
  , phaseOomKilled :: Bool
  -- ^ Whether a process of the container was killed when it had used all
  -- its memory, as docker says: the log is the delivery's own and can say
  -- anything. Docker is not asked after a phase that ended well or reached
  -- its time limit.
  , phaseLog :: Text
  , phaseRefused :: [Text]
  -- ^ Hosts the proxy refused, which the fetch phase names.
  }
  deriving stock (Eq, Show)

-- | The lines a run's harness printed, and docker's hint to its help, which
-- never count as a failure.
noise :: Text -> Bool
noise line =
  T.isPrefixOf "[dfreview]" line
    || T.isPrefixOf "SHA=" line
    || T.isInfixOf "'docker run --help'" line
    || T.all isSpace line

-- | A failed log's 'errorLine', as a run's reason quotes it.
failLine :: Text -> Text
failLine = quoted . errorLine

-- | Docker's error in what one of its commands printed, and of a long one
-- its end, which names the cause.
dockerError :: Text -> Text
dockerError = T.takeEnd 300 . errorLine

-- | The one line of a failed log most worth quoting: the last error line of
-- the main command's own output. A runner's own summary says only that
-- something failed, so the line naming the failed test or the compile error
-- is preferred over it.
errorLine :: Text -> Text
errorLine logText = chosen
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
compileError logText = firstError (jvmErrors <> patterns) (filter (not . noise) (linesOf logText))
  where
    patterns =
      [ regex "\\berror\\[E\\d+\\]"
      , regex "\\berror: could not compile\\b"
      , regex "\\berror TS\\d+\\b"
      , regex "^\\S+\\.go:\\d+:\\d+: "
      , regex "^\\s*Severity:\\s+DsError\\b"
      , regex "^\\s*(?:SyntaxError|IndentationError): "
      ]

-- | The lines in which the compilers of Java, Kotlin and Scala reject a
-- source file, as Maven, Gradle and sbt print them. Maven's checkstyle
-- plugin names a place in both forms too, but puts the rule's group in
-- round brackets after it, or the rule's name in square ones at the end.
jvmErrors :: [Regex]
jvmErrors =
  [ regex "\\.(?:java|kt|scala):\\[\\d+,\\d+\\] (?!\\([a-z]+\\) )"
  , regex "\\.(?:java|kt|scala):\\d+:(?: error:|\\d+:? )(?!.* \\[\\w+\\]$)"
  ]

-- | A line that says the project needs a newer compiler or runtime than
-- the test environment's image has. The errors that follow are then the
-- image's shortfall, not the delivery's.
toolchainTooOld :: Text -> Maybe Text
toolchainTooOld logText = firstError patterns (linesOf logText)
  where
    patterns =
      [ regex "requires rustc \\d|rustc [\\d.]+ is not supported"
      , regex "invalid (?:source|target) release|Unsupported class file major version|class file has wrong version \\d|release version \\d+ not supported"
      , regex "go\\.mod requires go >= |requires go1\\.\\d+"
      , regex "The engine \"node\" is incompatible|Unsupported engine"
      , regex "(?i)sdk version \\S+ is not installed"
      ]

-- | The first of some lines that one of the patterns matches and that no
-- build tool printed as a warning.
firstError :: [Regex] -> [Text] -> Maybe Text
firstError patterns = find (\line -> not (warning line) && any (`matches` line) patterns)

-- | A line a build tool prints as a warning: Maven's, sbt's, Kotlin's,
-- npm's or pnpm's. It can name a line of a file as an error does, or an
-- engine a package asks for, but the build went on after it.
warning :: Text -> Bool
warning = matches (regexI "^\\s*(?:\\[?warn(?:ing)?[\\]: ]|npm warn |w: )")

-- | The exit code of a project's build step, when the planned command
-- printed it between the build and the tests (see
-- "Dfreview.Sandbox.Plan.Node"). The tests run whatever the build did, so
-- the command's own exit code does not show a failed build.
buildExit :: Text -> Maybe Int
buildExit logText = case reverse [code | Just [code] <- map (captures buildExitLine) (linesOf logText)] of
  code : _ -> Just (number code)
  [] -> Nothing

-- | The line that gives the build's exit code, in ASCII digits, the only
-- ones 'number' can read.
buildExitLine :: Regex
buildExitLine = regex "^\\[dfreview\\] build exited ([0-9]+)\\s*$"

-- | The number that a run of digits names, as the build's exit code.
number :: Text -> Int
number t = T.foldl' step 0 t
  where
    step total digit = total * 10 + digitToInt digit

-- | Whether a phase ended well: its command exited 0, and so did the
-- project's build step, when it had one.
cleanExit :: Maybe Int -> Text -> Bool
cleanExit exit logText = exit == Just 0 && not (buildFailed logText)

-- | Whether the log says that the project's build step did not exit 0.
buildFailed :: Text -> Bool
buildFailed logText = maybe False (/= 0) (buildExit logText)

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
    | otherwise -> fetchFailed fetch
  Just outcome
    | phaseTimedOut outcome -> (Unverified, "the run reached its time limit before it ended")
    | phaseExit outcome == Just 127 -> (Unverified, "the test environment's image does not have a tool the run needs")
    | failedTests > 0 -> (Fail, "the project's own tests failed: " <> failLine logText <> memoryKill)
    | cleanExit (phaseExit outcome) logText -> passed
    | killed -> (Unverified, "the run was stopped when it used all the memory one container has")
    | Just line <- toolchainTooOld logText -> (Unverified, needsNewerToolchain line)
    | Just line <- compileError logText -> (Fail, notCompiled line)
    | phaseExit outcome == Just 0 ->
        (Unverified, "the project's build step did not end cleanly, for a reason the log does not show: " <> failLine logText)
    | otherwise ->
        (Unverified, "the run's command did not end cleanly, for a reason the log does not show: " <> failLine logText)
    where
      -- without the codes that colour it, as its tests are counted: a code
      -- hides a compiler's error or a tool's warning, and the cut of a quoted
      -- line could leave one without its end before the words that follow
      logText = clean (phaseLog outcome)
      counts = testCounts logText
      failedTests = maybe 0 testsFailed counts
      killed = phaseOomKilled outcome
      memoryKill = if killed then "; docker killed a process of the run for its memory" else ""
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

-- | The exits of @docker run@ that can mean the container never started:
-- 125 when docker could not create or start it, and 126 or 127 when the
-- error says that a file could not be run or is not there. A command that
-- ran in the container can end with each of them too.
startFailures :: [Int]
startFailures = [125, 126, 127]

-- | Why docker did not start a phase's container, if it did not. After one
-- of 'startFailures' such a container shows the year 1 as its start time,
-- or is not there after an exit of 125. One whose command ran shows a real
-- start time, whatever its exit. The reason quotes docker's error.
notStarted
  :: Maybe Int
  -- ^ How the docker command ended.
  -> Maybe Text
  -- ^ The container's start time as @docker inspect@ gives it, or
  -- 'Nothing' when there is no container or docker was not asked.
  -> Text
  -- ^ What the docker command printed.
  -> Maybe Text
notStarted exit startedAt logText = do
  code <- exit
  guard (code `elem` startFailures && maybe (code == 125) (T.isPrefixOf "0001-01-01") startedAt)
  pure ("docker could not start its container: " <> dockerError logText)

-- | The words of a fetch that failed: what the run could not do, or that
-- the delivered code did not compile, since Maven, Gradle and sbt compile
-- it while they fetch, and only once they have what it needs: a host the
-- proxy refused does not excuse a compiler's error, though the words name
-- it too. No other plan compiles the delivered code there, so no other
-- compiler's error is read.
fetchFailed :: PhaseOutcome -> (Status, Text)
fetchFailed fetch
  | Just (status, cause) <- stopped = (status, cause <> maybe "" ("; the proxy refused " <>) hosts)
  | Just names <- hosts = (Unverified, "the fetch needed " <> names <> ", which is not an approved package source")
  | otherwise = (Unverified, "the fetch failed, so its dependencies could not be fetched: " <> failLine logText)
  where
    logText = clean (phaseLog fetch)
    -- the hosts the proxy refused, if it refused any
    hosts = case phaseRefused fetch of
      [] -> Nothing
      names -> Just (T.intercalate ", " names)
    -- what stopped the fetch, when it was more than a failed download
    stopped
      | phaseTimedOut fetch = Just (Unverified, "the fetch of the dependencies reached its time limit")
      | phaseExit fetch == Just 127 = Just (Unverified, "the test environment's image does not have a tool the fetch needs")
      | phaseOomKilled fetch = Just (Unverified, "the fetch was stopped when it used all the memory one container has")
      | Just line <- toolchainTooOld logText = Just (Unverified, needsNewerToolchain line)
      | Just line <- firstError jvmErrors (linesOf logText) = Just (Fail, notCompiled line)
      | otherwise = Nothing

-- | The words for delivered code that does not compile, from the
-- compiler's line.
notCompiled :: Text -> Text
notCompiled line = "the delivered code did not compile: " <> quoted line

-- | The words for a project that needs a newer toolchain, from the line
-- that says so.
needsNewerToolchain :: Text -> Text
needsNewerToolchain line = "the project needs a newer toolchain than the test environment has: " <> quoted line

-- | A line of a log as a run's reason quotes it: without the blanks around
-- it, and at most its first 200 characters.
quoted :: Text -> Text
quoted = T.take 200 . T.strip
