-- | What one run's output means: the counts of its test runner, the first
-- failed tests or the one line of a failed log worth quoting, and the status
-- the run's two phases give.
--
-- The rule for the status is this. A run fails when the log shows that the
-- delivered code itself is at fault: its tests failed, or it did not
-- compile. A run is unverified when the test environment is at fault or
-- the cause cannot be told: a download that failed, a time or a memory
-- limit, a full disk or @\/tmp@, a tool, a toolchain version or a C library
-- the image lacks, a DAR the repository does not hold or that was not
-- downloaded, a package that TypeScript did not find, a Canton sandbox of the
-- run's own that did not start or stopped answering, or a node, a fresh
-- ledger, Docker, a browser, credentials, a Python module, the network or
-- another service that the run or each of its failed tests needed
-- ("Dfreview.Sandbox.Output.Needs"). So is a run that ended
-- well when Cargo left a published crate out of its build, or when no script
-- ran on its sandbox. What the review could not run is never held against the
-- delivery.
module Dfreview.Sandbox.Output
  ( PhaseOutcome (..)
  , failLine
  , dockerError
  , failedBuild
  , cleanExit
  , classify
  , localnetNeedOf
  , recordedCounts
  , notStarted
  ) where

import Control.Applicative ((<|>))
import Control.Monad (guard, mfilter)
import Data.Char (isSpace)
import Data.Containers.ListUtils (nubOrd)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, allCaptures, capture, captures, matches, regex, regexI, replaceAll)
import Dfreview.Sandbox.Output.Counts (buildDoneLine, clean, counting, countsOf, ownBuild, packagesFailedWhole, runnerPrefix)
import Dfreview.Sandbox.Output.Counts.Go (startedTest)
import Dfreview.Sandbox.Output.Counts.Summary (emptyCounts)
import Dfreview.Sandbox.Output.Needs (Need (..), localnetNeeds, logNeed, noLogin, noNetwork, ownFailures, testsNeed, withNeeds)
import Dfreview.Sandbox.Output.Reports (Report (..), failedReports)
import Dfreview.Sandbox.Plan.DamlPackages (fetchWords, remoteWords)
import Dfreview.Sandbox.Plan.DamlScript (sandboxNotStarted, sandboxStarted)
import Dfreview.Sandbox.Plan.Jvm (jdks)
import Dfreview.Sandbox.Plan.Node (neitherScript)
import Dfreview.Sandbox.Plan.Packages (probeCrate)
import Dfreview.Text (cut, cutMiddle, linesOf, more, plural, sentenceList, upTo)
import Dfreview.Types.Check (Status (..), TestCounts (..))
import Dfreview.Types.Sandbox (Network (..))
import Text.Read (readMaybe)

-- | What one phase's container ended with.
data PhaseOutcome = PhaseOutcome
  { phaseExit :: Maybe Int
  , phaseTimedOut :: Bool
  , phaseOomKilled :: Bool
  -- ^ Whether a process of the container was killed when it had used all
  -- its memory, as docker says: the log is the delivery's own and can say
  -- anything. Docker is not asked after a phase that ended well or reached
  -- its time limit.
  , phaseDiskUsed :: Maybe Int
  -- ^ How many percent of the session's disk were in use after the phase,
  -- or 'Nothing' when that could not be read. It is not read after a phase
  -- that docker is not asked about.
  , phaseLog :: Text
  , phaseRefused :: [Text]
  -- ^ Hosts the proxy refused, which the fetch phase names.
  }
  deriving stock (Eq, Show)

-- | The lines a run's harness printed, docker's hint to its help, npm's
-- pointer to its own log, sbt's to its own and its question what to do next,
-- those of 'mavenPointer', Cabal's heading with the number of the error that
-- stands below it, the two lines that damlc prints before a package's tests
-- when there is no network, and those of 'callStack'. None counts as a failure.
noise :: Text -> Bool
noise line =
  T.isPrefixOf "[dfreview]" line
    || T.isPrefixOf "SHA=" line
    || T.isInfixOf "'docker run --help'" line
    || T.isPrefixOf "npm error A complete log of this run" line
    || T.isInfixOf "Use 'last' for the full log" line
    || T.isInfixOf "(r)etry, (q)uit, (l)ast, or (i)gnore?" line
    || T.isPrefixOf "Error: [Cabal-" line
    || T.isInfixOf "[test ScriptService]" line
    || T.isInfixOf "Failed to find a usable hardware address" line
    || matches mavenPointer line
    || matches callStack line
    || T.all isSpace line

-- | A line that Maven prints after its errors to say where to read more or
-- how to resume the build, or an empty one between them.
mavenPointer :: Regex
mavenPointer =
  regex
    "^\\[ERROR\\]\\s*(?:$|(?:-> )?\\[Help \\d+\\]|mvn .* -rf \
    \|(?:See|To see|Please refer to|Re-run Maven|For more information|After correcting the problems,) )"

-- | A line of the call stack that a Haskell program, such as damlc, prints
-- below the words of its error.
callStack :: Regex
callStack = regex "^(?:(?:CallStack \\(from HasCallStack\\)|HasCallStack backtrace):|\\s+\\S+, called at )"

-- | A failed log's 'errorLine', as a run's reason quotes it.
failLine :: Text -> Text
failLine = quoted . errorLine

-- | Docker's error in what one of its commands printed, and of a long one
-- its end, which names the cause.
dockerError :: Text -> Text
dockerError = T.takeEnd 300 . errorLine

-- | The one line of a failed log most worth quoting, from the main command's
-- own output: the last that speaks of an error and is no 'warning', else the
-- one that says what is missing, when only indented hints follow it, else the
-- last of all. A runner's own summary says only that something failed, so the
-- line naming the failed test or the compile error is preferred over it.
errorLine :: Text -> Text
errorLine logText = fromMaybe "no output" (firstError [errorWord] fromLast <|> missing <|> listToMaybe fromLast)
  where
    missing = mfilter (matches missingThing) (find (\line -> T.stripStart line == line) fromLast)
    fromLast = reverse [line | line <- linesOf logText, not (noise line), not (matches summaryLine (T.stripStart line))]

-- | A word of an error.
errorWord :: Regex
errorWord = regexI "\\b(?:error|failed|exception|fatal)\\b"

-- | The start of a line that names what a command did not find.
missingThing :: Regex
missingThing = regexI "^\\s*missing\\b"

-- | The start of a line in which a tool sums up its tests, its tasks or a step.
summaryLine :: Regex
summaryLine =
  regexI
    "^(?:test result:|tests:|tests run:|[0-9]+ (?:passed|failed|passing|failing)|=+\\s|> Task \
    \|BUILD FAILED in |\\[error\\] Total time: |➤ YN0000: (?:┌|└|· Failed with errors) )"

-- | The first line where a compiler rejects the project's own source:
-- Rust, TypeScript, Java, Kotlin, Scala, Go, Daml, Haskell and Python. It
-- names the crate, or the package of a workspace, that the line is about,
-- when the log does. A Daml error is a block of fields, so its words are those
-- after @Message:@, up to the next block or to damlc's own line. Of a crate it
-- also names the target, such as a test, when that is not the library. The logs
-- of dependencies that did not build, which Cabal prints last, are not read.
compileError :: Text -> Maybe Text
compileError logText = case fromError (damlError : ghcError : jvmErrors <> patterns) (filter (not . noise) ownLines) of
  line : rest
    | matches damlError line -> Just (messageOf rest)
    | matches ghcError line -> Just (ghcMessage logText line rest)
    | otherwise -> Just (inPackage line rest)
  [] -> Nothing
  where
    ownLines = takeWhile (not . T.isPrefixOf "Build log (") (linesOf logText)
    messageOf = T.strip . snd . T.breakOnEnd "Message:" . T.unwords . map T.strip . takeWhile (not . afterMessage)
    afterMessage line = any (`T.isPrefixOf` line) ["File: ", "damlc: "]
    -- the first package named after the line; a line that pnpm printed with
    -- its package's prefix, or cargo's own, names the package itself
    inPackage line rest
      | not (any (`matches` line) [runnerPrefix, failedPackage])
      , Just [name, target] <- captures failedPackage (T.unlines rest) =
          "in " <> name <> target <> ", " <> T.strip line
      | otherwise = line
    patterns =
      [ regex "\\berror\\[E\\d+\\]"
      , regex "\\berror: could not compile\\b"
      , regex "\\berror TS\\d+\\b"
      , regex "^\\S+\\.go:\\d+:\\d+: "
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

-- | GHC's line with the place and the code of an error.
ghcError :: Regex
ghcError = regex "^\\S+: error: \\[GHC-\\d+\\]"

-- | An error of GHC, given the whole log, the error's line and those after it.
-- A line that ends with the code has the error's words below it. Cabal names the
-- packages that it did not build at its end, after the errors of them all and
-- the logs of dependencies, so the error's package is known, and named, only
-- when it is the only one in the whole log.
ghcMessage :: Text -> Text -> [Text] -> Text
ghcMessage logText line rest = package <> T.unwords (line : [T.strip below | "]" `T.isSuffixOf` line, below <- take 1 rest])
  where
    package = case nubOrd (concat (allCaptures notBuiltPackage logText)) of
      [name] -> "in " <> name <> ", "
      _ -> ""

-- | The package that Cabal says it did not build, or not in one of its parts,
-- as in @Failed to build test:spec from ledger-0.1.0.0.@
notBuiltPackage :: Regex
notBuiltPackage = regex "^Failed to build (?:\\S+ from )?(\\S*[^\\s.])"

-- | The package that did not compile: the crate, which cargo names after the
-- compiler's errors, or the package of a workspace whose script failed, which
-- @pnpm -r@ and npm's @--workspaces@ name after the script's own output. A
-- script runs in its package's folder, and a compiler names files from there.
-- The second group is the target of the crate, as cargo writes it after the
-- crate, unless that is the library.
failedPackage :: Regex
failedPackage = regex "(?:ERR_PNPM_RECURSIVE_RUN_FIRST_FAIL\\s+|npm error workspace\\s+|error: could not compile `)([^\\s`]+)(?:`( \\((?!lib\\))[^)]+\\)))?"

-- | What a run says of the published crates that Cargo left out of its
-- build, if any.
notBuiltCrates :: Text -> Maybe Text
notBuiltCrates logText = case concat (allCaptures leftOutCrate logText) of
  [] -> Nothing
  crates -> Just ("the review did not build " <> sentenceList crates <> ", since Cargo builds a dependency only when it has a library")

-- | Cargo's warning that it leaves out a crate that the 'probeCrate' depends
-- on, after which it builds the others. A project's own build can print such
-- a warning too, but not in that name.
leftOutCrate :: Regex
leftOutCrate = regex ("^warning: " <> probeCrate <> " v\\S+ \\(\\S+\\) ignoring invalid dependency `([^`]+)` which is missing a lib target$")

-- | The field of a Daml error's block that comes before its message.
damlError :: Regex
damlError = regex "^\\s*Severity:\\s+DsError\\b"

-- | A line that says a Daml SDK that the project pins is not installed, by
-- dpm's code for that or in words. That SDK can be older than the image's
-- as well as newer.
sdkMissing :: Text -> Maybe Text
sdkMissing = firstError [regex "SDK_NOT_INSTALLED", regexI "sdk version \\S+ is not installed"] . linesOf

-- | A line that says a Haskell project needs another GHC than the image's:
-- the project names one, it or a dependency does not allow the version of
-- @base@ that comes with this one, and Cabal installs no other, or its code
-- turns on an extension that this one does not know.
otherGhc :: Text -> Maybe Text
otherGhc = firstError patterns . linesOf
  where
    patterns =
      [ regex "^Cannot find the program 'ghc'"
      , regex "rejecting: .*\\bbase(?:-|==)[\\d.]+/installed-"
      , regex "^\\s*Unsupported extension: [A-Z]"
      ]

-- | A line that says a C library of a Haskell package is not in the image:
-- one that Cabal looks for itself, or by @pkg-config@.
cLibraryMissing :: Text -> Maybe Text
cLibraryMissing = firstError [regex "^\\* Missing \\(or bad\\) C librar", regex "\\(conflict: pkg-config package "] . linesOf

-- | A line that says TypeScript did not find a package or its types. The other
-- errors of the same build can follow from that, and the package can be missing
-- because the review installs what one folder of the project asks for, and not
-- what the folder above it does. A file of the project's own that is not there
-- is no package.
packageMissing :: Text -> Maybe Text
packageMissing = firstError patterns . linesOf
  where
    patterns =
      [ regex "\\berror TS2307: Cannot find module '(?![./~#]|@/)"
      , regex "\\berror TS2688: Cannot find type definition file for '(?![./])"
      , regex "\\berror TS\\d+: .*Do you need to install type definitions for "
      ]

-- | The DAR a Daml package is built against that is not there. A project
-- often fetches such files with a step of its own, which the review does
-- not run, so the delivery is not at fault for the failed build.
missingDar :: Text -> Maybe Text
missingDar logText = case T.breakOn ".dar: openBinaryFile: does not exist" logText of
  (before, rest) | not (T.null rest) -> Just (T.takeWhileEnd (not . isSpace) before <> ".dar")
  _ -> Nothing

-- | dpm's words for a DAR from outside the delivered repository that a build
-- needs and that was not downloaded before it.
notInstalled :: Regex
notInstalled = regex "DAR_NOT_INSTALLED: (\\S+) is not installed"

-- | The DAR from outside the delivered repository at which a fetch ended: the
-- last one that dpm names after the last package that it was done with.
unfetchedDar :: Text -> Maybe Text
unfetchedDar = lastCapture dpmDar . snd . T.breakOnEnd "No opt-in components to install"

-- | The group of a pattern that has one, in the last match.
lastCapture :: Regex -> Text -> Maybe Text
lastCapture r = listToMaybe . reverse . concat . allCaptures r

-- | How @dpm install package@ names a DAR that it downloads: before the
-- download or, when the DAR is an asset of a release, in its error.
dpmDar :: Regex
dpmDar = regex "(?:installing (?:git )?dar|git release asset) \"([^\"]+)\""

-- | The reason for a build without this DAR, given the words that say why.
withoutDar :: Text -> Text -> Text
withoutDar dar why = "the build needs " <> quoted dar <> why

-- | A line that says the project needs a newer compiler, runtime or build
-- tool than the test environment's image has. The errors that follow are
-- then the image's shortfall, not the delivery's.
toolchainTooOld :: Text -> Maybe Text
toolchainTooOld logText = firstError (javaTooOld <> patterns) (linesOf logText)
  where
    patterns =
      [ regex "requires rustc \\d|rustc [\\d.]+ is not supported"
      , regex "invalid (?:source|target) release|Unsupported class file major version|class file has wrong version \\d|release version \\d+ not supported"
      , regex "go\\.mod requires go >= |requires go1\\.\\d+"
      , regex "The engine \"node\" is incompatible|Unsupported engine"
      ]

-- | The lines in which a Java build asks for a newer Java or Maven than the
-- image has. Maven's enforcer names the range that the project allows. The
-- run may be on an older JDK than the image's newest, so a range of JDKs
-- counts only when it starts with a 'newerJava'. The image has one Maven, so
-- a range of Mavens counts when it has no upper end. A rule that only warns
-- prints its line without @[ERROR]@. Gradle names the version that it did
-- not find among the image's.
javaTooOld :: [Regex]
javaTooOld =
  [ regex ("^\\[ERROR\\] Detected JDK .* not in the allowed range [\\[(]" <> newerJava)
  , regex "^\\[ERROR\\] Detected Maven Version: .* not in the allowed range [\\[(][\\w.-]+,\\)"
  , regex ("\\{languageVersion=" <> newerJava)
  ]

-- | The number of a Java newer than each of the image's 'jdks'.
newerJava :: Text
newerJava = "(?:" <> T.intercalate "|" [T.pack (show java) | java <- [maximum jdks + 1 .. 99]] <> ")"

-- | The words of a tool that ran out of memory by itself, which docker does
-- not report: the JVM's, Node's, and what the system answers to a call for
-- memory that it does not have, as Go or the C library writes it. The JVM's
-- error for a thread that it could not start has the same name, but the limit
-- of processes gives it too.
outOfMemory :: [Regex]
outOfMemory =
  [ regex "java\\.lang\\.OutOfMemoryError: (?!unable to create )"
  , regex "JavaScript heap out of memory"
  , regex "[Cc]annot allocate memory"
  ]

-- | The first of some lines that one of the patterns matches and that no
-- build tool printed as a warning.
firstError :: [Regex] -> [Text] -> Maybe Text
firstError patterns = listToMaybe . fromError patterns

-- | Some lines from their 'firstError' on.
fromError :: [Regex] -> [Text] -> [Text]
fromError patterns = dropWhile (\line -> warning line || not (any (`matches` line) patterns))

-- | A line a build tool prints as a warning: Maven's, sbt's, Kotlin's,
-- npm's or pnpm's. It can name a line of a file as an error does, or an
-- engine a package asks for, but the build went on after it.
warning :: Text -> Bool
warning = matches (regexI "^\\s*(?:\\[?warn(?:ing)?[\\]: ]|npm warn |w: )")

-- | What a project's build step printed, when it did not exit 0: the lines
-- up to the one with its exit code, which the planned command prints between
-- the build and the tests ('Dfreview.Sandbox.Plan.Common.buildThen'). The tests
-- run whatever the build did, so the command's own exit code does not show a
-- failed build, and a later line with a 0, which the tests can print, takes
-- nothing back. The log is read as the container wrote it: 'clean' would
-- take the words' first bracket for the end of a colour code that the build
-- left unfinished.
failedBuild :: Text -> Maybe Text
failedBuild logText = case break failed (linesOf logText) of
  (before, line : _) -> Just (T.unlines (before <> [line]))
  (_, []) -> Nothing
  where
    failed line = case captures buildDoneLine line of
      Just [name, code] -> name == ownBuild && code /= "0"
      _ -> False

-- | Whether a phase ended well: its command exited 0, so did the project's
-- build step, when it had one, and no test failed. A project can have its
-- test runner exit 0 all the same, as Maven's @testFailureIgnore@ does. It
-- is given what 'failedBuild' reads in the phase's log, and the log's test
-- counts.
cleanExit :: Maybe Int -> Maybe Text -> Maybe TestCounts -> Bool
cleanExit exit buildLog counts = exit == Just 0 && isNothing buildLog && maybe 0 testsFailed counts == 0

-- | The status of one run, from its two phases, and one sentence that
-- says why. The module's header states the rule.
classify
  :: Network
  -- ^ What the test phase could reach.
  -> PhaseOutcome
  -- ^ The fetch phase.
  -> Maybe PhaseOutcome
  -- ^ The test phase, when the fetch got as far as one.
  -> (Status, Text)
classify network fetch test = case test of
  Nothing
    -- phase 1 worked and the plan has no phase 2; a host refused along the
    -- way did not stop it
    | phaseExit fetch == Just 0 && not (phaseTimedOut fetch) -> (Pass, nothingRan)
    | otherwise -> fetchFailed fetch
    where
      nothingRan
        | neitherScript `T.isInfixOf` phaseLog fetch = "the project's " <> neitherScript <> ", so only its dependencies were installed"
        | otherwise = "the project has no build or test command that the review runs"
  Just outcome
    | Just result <- timeOrTool "the run" outcome -> result
    | not endedWell, Just result <- diskFilled "the run" outcome <|> tmpFilled failedTests logText -> result
    | failedTests > 0 -> failed
    | endedWell -> maybe passed (Unverified,) (notBuilt <|> noScript counts logText)
    | otherwise -> (status, why <> foldMap ("; " <>) notBuilt)
    where
      buildLog = failedBuild (phaseLog outcome)
      -- what did not end cleanly, with its own part of the log: the build
      -- alone when the command exited 0, as the tests after it then passed
      (step, unclean) = case buildLog of
        Just printed | phaseExit outcome == Just 0 -> ("the project's build step", outcome{phaseLog = printed})
        _ -> ("the run's command", outcome)
      uncleanLog = shownLog unclean
      logText = shownLog outcome
      notBuilt = notBuiltCrates logText
      -- why a run did not end well when no test failed
      (status, why)
        | Just result <- memoryOrCompiler "the run" compileError unclean = result
        | sandboxNotStarted `T.isInfixOf` uncleanLog =
            (Unverified, "the Canton sandbox that the review starts for the scripts did not start in time, so none of them ran")
        | Just need <- logNeed network uncleanLog = (Unverified, step <> " needs " <> notProvided uncleanLog need)
        | otherwise = (Unverified, step <> " did not end cleanly: " <> failLine uncleanLog)
      counted = counting (phaseLog outcome)
      counts = countsOf counted
      failedTests = maybe 0 testsFailed counts
      endedWell = cleanExit (phaseExit outcome) buildLog counts
      reports = withNeeds network (failedReports (linesOf logText))
      failed = case testsNeed failedTests reports of
        Nothing ->
          (Fail, "the project's own tests failed: " <> failure <> failedWhole <> memoryKill)
        Just need
          -- what stopped the build comes before what the tests that ran
          -- after it lacked
          | Just result <- buildStopped outcome -> result
          | Just named <- stopped -> (Unverified, testsNeedWords <> lacking logText need <> named <> memoryKill)
          | otherwise -> (Unverified, testsNeedWords <> notProvided logText need <> memoryKill)
      -- the first three tests that failed for a reason of their own, one that
      -- failed again with the same error named once, and how many more failed,
      -- else the log's error. The log of a go test without -v names more tests
      -- than are counted, since each package counts as one there
      failure = case splitAt 3 (nubOrd own) of
        ([], _) -> failLine logText
        (named, others) ->
          let left = length others + max 0 (failedTests - length packages - length own)
           in T.intercalate "; " (named <> ["and " <> more left | left > 0])
      own = map (cut 150) (ownFailures reports)
      failedWhole = fromMaybe "" (naming "each package that failed with no failed test counts as one")
      stopped = naming (stoppedWords (length packages) logText (map fst reports))
      -- the go packages that failed with no failed test, if there are any,
      -- after what is said of them
      naming what = "; " <> what <> ": " <> upTo 3 more packages <$ guard (not (null packages))
      packages = packagesFailedWhole counted
      memoryKill = if phaseOomKilled outcome then "; docker killed a process of the run for its memory" else ""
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

-- | Why a run of a Daml package's scripts on a sandbox shows nothing though
-- it ended well, given its test counts and its log: the package can have no
-- script, or only some that take an argument, which @dpm script@ leaves out.
noScript :: Maybe TestCounts -> Text -> Maybe Text
noScript counts logText =
  "the log shows no script that ran on the Canton sandbox"
    <$ guard (isNothing counts && hadSandbox logText)

-- | Whether a Canton sandbox of the run's own started, as its log says.
hadSandbox :: Text -> Bool
hadSandbox = T.isInfixOf sandboxStarted

-- | How 'classify' begins the detail of a run each of whose failed tests
-- needed what the test environment does not provide.
testsNeedWords :: Text
testsNeedWords = "the project's own tests need "

-- | Which of 'localnetNeeds' a run's first failed test had, by the run's
-- detail as 'classify' writes it. A LocalNet can decide such a run.
localnetNeedOf :: Text -> Maybe Text
localnetNeedOf detail = find (\need -> (testsNeedWords <> need) `T.isPrefixOf` detail) localnetNeeds

-- | The test counts that a run's record gives, by the run's detail as
-- 'classify' writes it and the phase that ran last. A go package that
-- stopped for want of what the test environment does not provide failed no
-- test, so it is not among the failed ones then, though 'countsOf' has it
-- there. A log that counts nothing else gives no counts.
recordedCounts :: Text -> PhaseOutcome -> Maybe TestCounts
recordedCounts detail outcome
  | testsNeedWords `T.isPrefixOf` detail = mfilter (/= emptyCounts) (withoutPackages <$> countsOf counted)
  | otherwise = countsOf counted
  where
    counted = counting (phaseLog outcome)
    withoutPackages counts = counts{testsFailed = testsFailed counts - length (packagesFailedWhole counted)}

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
-- it too. No other plan compiles the delivered code there, so of the other
-- compilers' errors only 'packageMissing' is read, before those, and it fails
-- no run. A DAR that dpm could not fetch is named before
-- dpm's error, which may name its repository alone and gives the cause at its
-- end. A refused host is the cause only when the log shows no error, since a
-- tool can go on without a host that it asked for. The step can also stop for
-- another cause, such as a variable that the project's build lacks, so the
-- words speak of a download only when the log shows that one failed. They quote
-- the last cause that the log gives, else its 'failLine'.
fetchFailed :: PhaseOutcome -> (Status, Text)
fetchFailed fetch
  | Just (status, cause) <- stopped =
      (status, cause <> refused)
  | Just dar <- unfetchedDar logText =
      (Unverified, withoutDar dar remoteWords <> ": " <> cutMiddle 250 170 (errorLine logText) <> refused)
  | Just names <- hosts
  , not (says [errorWord]) =
      (Unverified, "the fetch needed " <> names <> ", which is not an approved package source")
  | otherwise =
      (Unverified, ended <> ": " <> maybe (failLine logText) quoted (lastCause logText) <> refused)
  where
    logText = shownLog fetch
    ended
      | says failedDownload = "the dependencies could not be downloaded"
      | otherwise = "the step that fetches the dependencies did not end cleanly"
    -- whether the log has such words in a line that is no warning
    says patterns = isJust (firstError patterns (linesOf logText))
    -- what stopped the fetch, when it was more than a failed download
    stopped =
      timeOrTool "the fetch" fetch
        <|> diskFilled "the fetch" fetch
        <|> memoryOrCompiler "the fetch" (firstError jvmErrors . linesOf) fetch
    refused = maybe "" ("; the proxy refused " <>) hosts
    -- the hosts the proxy refused, if it refused any
    hosts = case phaseRefused fetch of
      [] -> Nothing
      names -> Just (T.intercalate ", " names)

-- | The words of a line that shows that a download failed: a tool's own for
-- what it asked for or did not get, and those of 'noLogin' and 'noNetwork'.
failedDownload :: [Regex]
failedDownload =
  [ regexI "\\b(?:GET|HEAD) ['\"]?http|\\bunable to access 'http|\\brequest to http\\S+ failed\\b"
  , regexI "\\b(?:failed to|could not|error) (?:clone|download|fetch|transfer)"
  , regexI "\\bcould not resolve dependencies for project |\\bremote server failed to provide "
  , noLogin
  ]
    <> noNetwork

-- | The last cause that a log gives of an error: after 'causedBy', else the last
-- 'gradleCause' of what went wrong in a Gradle build, above its hints.
lastCause :: Text -> Maybe Text
lastCause logText = lastCapture causedBy logText <|> lastCapture gradleCause wentWrong
  where
    wentWrong = fst (T.breakOn "\n* Try:" (snd (T.breakOn "\n* What went wrong:" logText)))

-- | The cause that a log gives of an error: after these words, as Java prints
-- it, also behind sbt's mark, or on the line below them, as cargo does.
causedBy :: Regex
causedBy = regex "^(?:\\[error\\] )?Caused by:\\s+(\\S.*)"

-- | A cause that Gradle gives, each on a line below the error that it caused.
gradleCause :: Regex
gradleCause = regex "^ *> (.+)"

-- | The result of a phase that ended before its command could do its work,
-- at its time limit or without a tool it needs. The words call the phase by
-- the given name.
timeOrTool :: Text -> PhaseOutcome -> Maybe (Status, Text)
timeOrTool phase outcome
  | phaseTimedOut outcome =
      Just (Unverified, phase <> " reached its time limit before it ended")
  | phaseExit outcome == Just 127 =
      Just (Unverified, "the test environment's image does not have a tool " <> phase <> " needs")
  | otherwise = Nothing

-- | The result of a phase that did not end well and left the session's disk
-- full: its failed tests, a killed process and a compiler's error can all
-- follow from that.
diskFilled :: Text -> PhaseOutcome -> Maybe (Status, Text)
diskFilled phase outcome
  | full (phaseDiskUsed outcome) =
      Just (Unverified, phase <> " used all the disk space the test environment gives one review")
  | otherwise = Nothing

-- | The same for a run that filled its @\/tmp@, as the line that phase 2
-- prints last says, or a tool's own words: Go empties its folder there before
-- that line is printed. The words do not count beside a failed test, which
-- can print them of a disk that it only pretends is full.
tmpFilled :: Int -> Text -> Maybe (Status, Text)
tmpFilled failedTests logText
  | full (tmpUsed logText) || (failedTests == 0 && any noSpaceInTmp (linesOf logText)) =
      Just (Unverified, "the run used all the space of its /tmp")
  | otherwise = Nothing

-- | Whether a file system is full, by how many percent of it are in use. A
-- number that could not be read counts as not full.
full :: Maybe Int -> Bool
full = maybe False (>= fullPercent)

-- | How many percent of a file system are in use when it counts as full. It
-- is not 100, since a tool that found no space has often removed the file
-- that it could not write.
fullPercent :: Int
fullPercent = 95

-- | How many percent of @\/tmp@ were in use after a run, rounded up as @df@
-- does, by the line that phase 2 prints last. 'Nothing' when the log does
-- not end with that line.
tmpUsed :: Text -> Maybe Int
tmpUsed logText = do
  [free, total] <- traverse (readMaybe . T.unpack) =<< captures tmpLine logText
  pure (100 - 100 * free `div` total)

-- | The line that phase 2 prints last, at the end of a log: further up, a
-- line like it is the project's own. The project can print the last line
-- too, so both numbers fit an 'Int', and the second is not 0.
tmpLine :: Regex
tmpLine = regex "^\\[dfreview\\] /tmp has ([0-9]{1,9}) of ([1-9][0-9]{0,8}) blocks free\\s*\\z"

-- | Whether a line has a tool's words for a file under @\/tmp@ that found no
-- space. A bare ENOSPC does not say that: it can be in a test's name, and
-- the limit on file watchers gives it too.
noSpaceInTmp :: Text -> Bool
noSpaceInTmp line = "no space left on device" `T.isInfixOf` T.toLower line && matches tmpPath line

-- | A path under @\/tmp@, and not a @tmp@ folder inside another path. Go
-- builds in a folder there, which its compiler writes as @$WORK@ and its
-- linker does not name.
tmpPath :: Regex
tmpPath = regex "(?<![\\w.])/tmp/|\\$WORK/|/link: mapping output file failed"

-- | The result of a phase that failed for its memory, for a Daml SDK, a newer
-- toolchain, another GHC or a C library that the image does not have, for a
-- DAR that the repository does not hold or that was not downloaded, for a
-- package that TypeScript did not find, or for delivered code that does not
-- compile, by the line of the compiler's error that the given function finds
-- in the log. Docker's word on the memory comes first and a tool's own comes
-- last: a log can say anything, so its words on memory excuse no compiler's
-- error.
memoryOrCompiler :: Text -> (Text -> Maybe Text) -> PhaseOutcome -> Maybe (Status, Text)
memoryOrCompiler phase compilerError outcome
  | phaseOomKilled outcome =
      Just (Unverified, phase <> " was stopped when it used all the memory one container has")
  | Just line <- sdkMissing logText =
      Just (Unverified, "the test environment does not have a Daml SDK that the project pins: " <> quoted line)
  | Just line <- toolchainTooOld logText =
      Just (Unverified, "the project needs a newer toolchain than the test environment has: " <> quoted line)
  | Just line <- otherGhc logText =
      Just (Unverified, "the project needs another version of the Haskell compiler than the test environment has: " <> quoted line)
  | Just line <- cLibraryMissing logText =
      Just (Unverified, "the project needs a C library that the test environment does not have: " <> quoted line)
  | Just dar <- missingDar logText =
      Just (Unverified, withoutDar dar (", which is not in the delivered repository" <> mayFetch dar))
  | Just dar <- capture notInstalled logText =
      Just (Unverified, withoutDar dar remoteWords)
  | Just line <- packageMissing logText =
      Just (Unverified, "the build needs a package that it did not find: " <> quoted line)
  | Just line <- compilerError logText =
      Just (Fail, "the delivered code did not compile: " <> quoted line)
  | Just line <- firstError outOfMemory (linesOf logText) =
      Just (Unverified, "a tool ran out of memory during " <> phase <> ": " <> quoted line)
  | otherwise = Nothing
  where
    logText = shownLog outcome
    -- a step that tried to fetch the DAR and could not would show in a host
    -- that the proxy refused, or in the log by what it lacked, which is read
    -- as that of an 'Offline' run so that no such line is left out
    mayFetch dar
      | null (phaseRefused outcome) && isNothing (logNeed Offline logText) = fetchWords dar
      | otherwise = ""

-- | What stopped the project's build step, when it failed, as its own part
-- of the log shows.
buildStopped :: PhaseOutcome -> Maybe (Status, Text)
buildStopped outcome = do
  buildLog <- failedBuild (phaseLog outcome)
  memoryOrCompiler "the run" compileError outcome{phaseLog = buildLog}

-- | A phase's log without the codes that colour it, as its tests are
-- counted: a code hides a compiler's error or a tool's warning, and the cut
-- of a quoted line could leave one without its end before the words that
-- follow.
shownLog :: PhaseOutcome -> Text
shownLog = clean . phaseLog

-- | The words for a need that the test environment does not meet, and the
-- line of the given log that shows it.
notProvided :: Text -> Need -> Text
notProvided logText need = lacking logText need <> ": " <> quoted (needLine need)

-- | The same words without the line. The node that a run with a sandbox of
-- its own did not reach is that sandbox.
lacking :: Text -> Need -> Text
lacking logText need = what <> lacked
  where
    what = needWhat need
    lacked
      | hadSandbox logText && what `elem` localnetNeeds =
          ", and the sandbox that the review started for the scripts stopped answering"
      | otherwise = ", which the test environment does not provide"

-- | What a run says of its go packages that failed with no failed test, by
-- their number, when they stopped for want of what the test environment does
-- not provide. That it was before their first test shows only in a log that
-- gives the start of the other tests, as that of @go test -v@ does.
stoppedWords :: Int -> Text -> [Report] -> Text
stoppedWords n logText reports
  | started (linesOf logText) && not (any (started . reportLines) whole) =
      stopped <> "before " <> (if n == 1 then "its" else "their") <> " first test"
  | otherwise = stopped <> "with no failed test"
  where
    stopped = plural n "package" <> " stopped "
    -- the report of such a package is the one with no test's name
    whole = filter (isNothing . reportName) reports
    started = any (isJust . startedTest)

-- | A line of a log as a run's reason quotes it: without the blanks around
-- it and the path in 'refusedJdk', and cut at 200 characters.
quoted :: Text -> Text
quoted = cut 200 . replaceAll refusedJdk "$1" . T.strip

-- | How the line starts in which Maven's enforcer refuses a JDK: its words,
-- and the JDK's path in the image's store, which is so long that the cut
-- could take the versions after it.
refusedJdk :: Regex
refusedJdk = regex "^(\\[ERROR\\] Detected JDK) \\S+(?= is version )"
