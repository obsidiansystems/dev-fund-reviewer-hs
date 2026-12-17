-- | The @### Runs@ section: one line per run of the test host's accepted
-- result, with its command, its commit, the network it had, how it ended
-- and where its log is.
module Dfreview.Post.Render.Runs (runsSection) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Fingerprint (lineId)
import Dfreview.Post.Escape (plain)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Text (code)
import Dfreview.Types.Check (TestCounts (..), countedTests)
import Dfreview.Types.Sandbox (LogFile (..), RunRecord (..), SandboxResult (..), networkWords)

-- | The section, as lines. A review with no runs has no section.
runsSection :: Int -> ReviewData -> [Text]
runsSection issue review = case maybe [] resultRuns (reviewResult review) of
  [] -> []
  runs -> ["### Runs", ""] <> map (runLine issue) runs <> [""]

-- | One run's line: its id, its command and commit, the network it had,
-- how it ended, its counts, and the log by its name and digest. A run
-- that never started says why in place of the network and the rest.
runLine :: Int -> RunRecord -> Text
runLine issue record =
  "- `"
    <> lineId issue "run" (recordId record)
    <> "` Run "
    <> plain 64 (recordId record)
    <> ", "
    <> code (recordCommand record)
    <> " on "
    <> code repo
    <> (if T.null (recordSha record) then "" else " at `" <> T.take 12 (recordSha record) <> "`")
    <> ended
  where
    -- a run the host refused names its repository as the model wrote it, line breaks included
    repo = T.unwords (T.words (recordRepo record))
    ended = case recordLog record of
      -- the host's own words, which can quote names the team chose
      Nothing -> ": " <> sentence (plain 400 (recordDetail record))
      Just _ ->
        ", "
          <> networkWords (recordNetwork record)
          <> ": "
          <> sentence (runText record)
          <> logWords record

-- | How a run ended, in the comment's words: its exit and its test counts.
runText :: RunRecord -> Text
runText record = end <> counts
  where
    end = case recordExit record of
      Just n -> "exit " <> T.pack (show n)
      Nothing -> "no exit code"
    counts = case recordTests record of
      Nothing -> ""
      Just tests -> ", " <> testWords tests

-- | What a test runner counted, each count that is not zero.
testWords :: TestCounts -> Text
testWords tests
  | null parts = "no tests"
  | otherwise = T.intercalate ", " parts
  where
    parts =
      filter
        (not . T.null)
        [ count (countedTests tests) "passed"
        , count (testsFailed tests) "failed"
        , count (testsSkipped tests) "skipped"
        , count (testsPrintedSkip tests) "printed a skip"
        ]
    count n word
      | n > 0 = T.pack (show n) <> " " <> word
      | otherwise = ""

-- | Where a run's log is, by name and digest.
logWords :: RunRecord -> Text
logWords record = case recordLog record of
  Nothing -> ""
  Just logFile ->
    " Log: `" <> logName logFile <> "`, sha256 `" <> T.take 12 (logSha256 logFile) <> "`."
