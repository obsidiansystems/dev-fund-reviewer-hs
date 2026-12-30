-- | The passed, failed and skipped tests that a test run's log states, read
-- from the summary lines of the common runners.
--
-- This module reads dpm's lines. The other runners' lines are read in the
-- sibling modules: cargo in "Dfreview.Sandbox.Output.Counts.Cargo", pytest,
-- node:test, jest, vitest and mocha in
-- "Dfreview.Sandbox.Output.Counts.Summary", go test in
-- "Dfreview.Sandbox.Output.Counts.Go", the JVM tools in
-- "Dfreview.Sandbox.Output.Counts.Jvm", and Cabal's test suites in
-- "Dfreview.Sandbox.Output.Counts.Cabal".
--
-- It reads these lines, among others:
--
-- * dpm: @daml/Main.daml:main: ok, 12 active contracts@, one line for each
--   Daml Script that passed, and @...: failed@ for one that did not. SDK 3.7
--   prints one line for each package instead:
--   @Test Summary (acme-notes): 1 failed, 2 passed@. Of the scripts that it
--   runs on a ledger, @Main:main SUCCESS@ and @Main:main FAILURE (...)@.
--
-- A log is read one line at a time, and a count starts afresh at the line
-- that says @[dfreview] setup done@ and at the line that says
-- @[dfreview] build exited 2@ or @[dfreview] the build before this script
-- exited 2@, so that the setup's or the build's own summary never adds to
-- the tests' count. Blank lines are not read, and of the lines over 500
-- characters only that of a script on a ledger, which also holds its error.
-- A runner's prefix is taken off each line, so that the packages of
-- @pnpm -r test@ count together.
--
-- The counts are what the log says. A project writes its own log, so a count
-- never decides that a run passed: the run's exit status decides that
-- elsewhere.
module Dfreview.Sandbox.Output.Counts
  ( testCounts
  , Counting
  , counting
  , countsOf
  , packagesFailedWhole
  , buildDoneLine
  , ownBuild
  , buildBeforeScript
  , saysSkipped
  , clean
  , runnerPrefix
  , scriptName
  , testedScript
  ) where

import Control.Applicative ((<|>))
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, captures, matches, regex, replaceAll)
import Dfreview.Sandbox.Output.Counts.Cabal (Cabal (cabalCounts), cabalLine, cabalStart)
import Dfreview.Sandbox.Output.Counts.Cargo
import Dfreview.Sandbox.Output.Counts.Go (Go, goFailedWhole, goFinish, goLine, goStart)
import Dfreview.Sandbox.Output.Counts.Jvm (Jvm, jvmCounts, jvmLine, jvmStart)
import Dfreview.Sandbox.Output.Counts.Skip (saysSkipped)
import Dfreview.Sandbox.Output.Counts.Summary
  ( Tally (..)
  , addCounts
  , emptyCounts
  , jestLine
  , mochaLine
  , nodeLine
  , numberOf
  , pytestLine
  , tallyStart
  )
import Dfreview.Types.Check (TestCounts (..))

-- | What a run's lines have said so far: the counts of each runner, and the
-- two markers that start the counting afresh.
data Counting = Counting
  { countingSetup :: Bool
  , countingBuilt :: Bool
  , countingCargo :: Cargo
  , countingPytest :: Tally
  , countingNodeTAP :: Tally
  , countingNodeSpec :: Tally
  , countingJest :: Tally
  , countingMocha :: Tally
  , countingGo :: Go
  , countingJvm :: Jvm
  , countingCabal :: Cabal
  , countingDpm :: TestCounts
  }

-- | Nothing has been read yet.
start :: Counting
start =
  Counting
    { countingSetup = False
    , countingBuilt = False
    , countingCargo = cargoStart
    , countingPytest = tallyStart
    , countingNodeTAP = tallyStart
    , countingNodeSpec = tallyStart
    , countingJest = tallyStart
    , countingMocha = tallyStart
    , countingGo = goStart
    , countingJvm = jvmStart
    , countingCabal = cabalStart
    , countingDpm = emptyCounts
    }

-- | The passed, failed and skipped tests that the log states, or 'Nothing'
-- when it states no summary this knows.
testCounts :: Text -> Maybe TestCounts
testCounts = countsOf . counting

-- | What the lines of a log say, for 'countsOf' and 'packagesFailedWhole'.
counting :: Text -> Counting
counting logText = foldl' step start (T.splitOn "\n" (clean logText))

-- | The go packages that failed with no failed test, in the order printed.
-- Each counts as one failed test.
packagesFailedWhole :: Counting -> [Text]
packagesFailedWhole = goFailedWhole . countingGo

-- | Read one line. A marker line starts the counting afresh instead.
step :: Counting -> Text -> Counting
step c raw
  | not (countingSetup c) && "[dfreview] setup done" `T.isSuffixOf` t = fresh c{countingSetup = True}
  | not (countingBuilt c) && matches buildDoneLine t = fresh c{countingBuilt = True}
  | counted raw = feed c (withoutRunner raw)
  | otherwise = c
  where
    t = T.strip raw

-- | The same state with every runner's counts empty, for a new command.
fresh :: Counting -> Counting
fresh c =
  c
    { countingCargo = cargoStart
    , countingPytest = tallyStart
    , countingNodeTAP = tallyStart
    , countingNodeSpec = tallyStart
    , countingJest = tallyStart
    , countingMocha = tallyStart
    , countingGo = goStart
    , countingJvm = jvmStart
    , countingCabal = cabalStart
    , countingDpm = emptyCounts
    }

-- | Give one line to every runner, without the carriage return that ends a
-- Windows line.
feed :: Counting -> Text -> Counting
feed c raw =
  c
    { countingCargo = cargoLine (countingCargo c) l
    , countingPytest = pytestLine (countingPytest c) l
    , countingNodeTAP = nodeLine "#" (countingNodeTAP c) l
    , countingNodeSpec = nodeLine "ℹ" (countingNodeSpec c) l
    , countingJest = jestLine (countingJest c) l
    , countingMocha = mochaLine (countingMocha c) l
    , countingGo = goLine (countingGo c) l
    , countingJvm = jvmLine (countingJvm c) l
    , countingCabal = cabalLine (countingCabal c) l
    , countingDpm = dpmLine (countingDpm c) l
    }
  where
    l = if T.isSuffixOf "\r" raw then T.dropEnd 1 raw else raw

-- | Add up the runners that the log showed. Go's line for each test and its
-- line for each package are two readings of one run, so only one of them is
-- used, and a package that failed with no failed test is in both. The
-- printed skips are at most the passed tests.
countsOf :: Counting -> Maybe TestCounts
countsOf c
  | null parts = Nothing
  | otherwise = Just total{testsPrintedSkip = printed}
  where
    cargo = countingCargo c
    (goPart, goSaid) = goFinish (countingGo c)
    dpm = countingDpm c
    parts =
      catMaybes
        [ if cargoSeen cargo then Just (cargoTally cargo) else Nothing
        , if tallySeen (countingPytest c) then Just (tallyCounts (countingPytest c)) else Nothing
        , if tallySeen (countingNodeTAP c) then Just (tallyCounts (countingNodeTAP c)) else Nothing
        , if tallySeen (countingNodeSpec c) then Just (tallyCounts (countingNodeSpec c)) else Nothing
        , if tallySeen (countingJest c) then Just (tallyCounts (countingJest c)) else Nothing
        , if tallySeen (countingMocha c) then Just (tallyCounts (countingMocha c)) else Nothing
        , jvmCounts (countingJvm c)
        , cabalCounts (countingCabal c)
        , goPart
        , if testsPassed dpm + testsFailed dpm > 0 then Just dpm else Nothing
        ]
    total = foldl' addCounts emptyCounts parts
    said = (if cargoSeen cargo then cargoSaidTotal cargo else 0) + goSaid
    printed = if said > 0 && testsPassed total > 0 then min said (testsPassed total) else 0

-- | dpm's line for one Daml Script and what became of it, for a script that
-- @dpm test@ ran or one that @dpm script@ ran on a ledger, or its line for all
-- the scripts of a package.
dpmLine :: TestCounts -> Text -> TestCounts
dpmLine c l = case captures damlScript l <|> captures ledgerScript l <|> captures packageSummary l of
  Just ["ok"] -> passed
  Just ["SUCCESS"] -> passed
  Just [_failed] -> c{testsFailed = testsFailed c + 1}
  Just [failing, passing] -> addCounts c emptyCounts{testsFailed = numberOf failing, testsPassed = numberOf passing}
  _ -> c
  where
    passed = c{testsPassed = testsPassed c + 1}

-- | A script that @dpm test@ ran and its result, which is a whole word.
damlScript :: Regex
damlScript = regex ("^" <> testedScript <> ": (ok|failed|FAILED)(?!\\w)")

-- | The line in which @dpm test@ of SDK 3.7 sums up the scripts of a package.
-- It names no failed ones when there are none.
packageSummary :: Regex
packageSummary = regex "^Test Summary \\(\\S+\\): (?:([0-9]+) failed, )?([0-9]+) passed$"

-- | A module, a script and its result, with the error in brackets after a
-- failure.
ledgerScript :: Regex
ledgerScript = regex ("^" <> scriptName <> " (SUCCESS|FAILURE)(?: \\(|$)")

-- | How @dpm script@ names a script: its module, a colon and its own name.
scriptName :: Text
scriptName = "[A-Z][\\w.]*:[\\w']+"

-- | How @dpm test@ names a script: its file, which ends in @.daml@, a colon and
-- its own name. Neither holds a blank.
testedScript :: Text
testedScript = "\\S+\\.daml:\\S+"

-- | The text without its terminal's colour and cursor sequences, one that
-- a cut left without its end included, and with each carriage return that
-- ends no line read as a line end.
clean :: Text -> Text
clean = replaceAll carriageReturn "\n" . replaceAll escapes ""
  where
    escapes = regex "\x1b\\[[0-9;?]*[ -/]*(?:[@-~]|$)"
    carriageReturn = regex "\\r(?!\\n)"

-- | Whether the runners read the line: a summary line is short, so blank
-- lines and lines over 500 characters go first. Only the line of a script
-- that ran on a ledger can be longer, since it also holds the script's error.
counted :: Text -> Bool
counted l = not (T.null (T.strip l)) && (T.length l <= 500 || matches ledgerScript l)

-- | A line without the prefix that a runner of several packages' scripts
-- puts before it.
withoutRunner :: Text -> Text
withoutRunner = replaceAll runnerPrefix ""

-- | The names that a planned command gives a project's build in the line with
-- its exit code: the build of the repository's own run, and the one before a
-- script that the model asked for.
ownBuild, buildBeforeScript :: Text
ownBuild = "build"
buildBeforeScript = "the build before this script"

-- | A line that ends with @[dfreview] build exited <code>@, or the same of
-- the build before a requested script: its name for the build, and the code.
-- The words stand after the build's own last line when that has no line end.
buildDoneLine :: Regex
buildDoneLine = regex ("\\[dfreview\\] (" <> ownBuild <> "|" <> buildBeforeScript <> ") exited ([0-9]+)$")

-- | The prefix a runner of several packages' scripts puts before a line.
runnerPrefix :: Regex
runnerPrefix = regex "^(?:(?:\\.|[\\w@.-]+(?:/[\\w@.-]+)+) [\\w:.-]+: |\\[[^\\]\\s]+\\]: |\\[[0-9]+\\] |(?:@[\\w.-]+/)?[\\w.-]+(?<!\\.daml):[A-Za-z][\\w:-]*: )"
