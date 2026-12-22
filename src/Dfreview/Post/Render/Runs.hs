-- | The @### Runs@ section: one line per run of the test host's accepted
-- result, with its command, its commit, the network it had, how it ended
-- and where its log is.
module Dfreview.Post.Render.Runs (runsSection, runPage) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.Fingerprint (lineId)
import Dfreview.Post.Escape (codeOf, oneLine, plain)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Types.Check (testWords)
import Dfreview.Types.Run (RunInfo (..))
import Dfreview.Types.Sandbox (LogFile (..), RunRecord (..), SandboxResult (..), networkWords)
import Dfreview.Types.Writes (StartArtifact (..))

-- | The section, as lines. A review with no runs has no section.
runsSection :: Int -> ReviewData -> [Text]
runsSection issue review = case maybe [] resultRuns (reviewResult review) of
  [] -> []
  runs -> ["### Runs", ""] <> map (runLine issue review) runs <> [""]

-- | One run's line: its id, its command and its commit when it has them,
-- the network it had, how it ended, its counts, and where its log is. A
-- run that never started says why in place of the network and the rest.
runLine :: Int -> ReviewData -> RunRecord -> Text
runLine issue review record =
  "- `"
    <> lineId issue "run" (recordId record)
    <> "` Run "
    <> plain 64 (recordId record)
    <> (if T.null (recordCommand record) then "" else ", " <> codeOf (recordCommand record))
    <> " on "
    <> codeOf (repoOf record)
    <> (if T.null (recordSha record) then "" else " at `" <> T.take 12 (recordSha record) <> "`")
    <> ended
  where
    ended = case recordLog record of
      -- the host's own words, which can quote names the team chose
      Nothing -> ": " <> sentence (plain 400 (recordDetail record))
      Just logFile ->
        ", "
          <> networkWords (recordNetwork record)
          <> ": "
          <> sentence (runText record)
          <> logWords review logFile

-- | The repository of a run, for its line. A record names it as the plan
-- does, @owner\/name at sha@, with a label such as @(Daml)@ after some;
-- the line gives the commit itself, cut short. A run the host refused
-- names it as the model wrote it, line breaks included.
repoOf :: RunRecord -> Text
repoOf record
  | T.null (recordSha record) = named
  | otherwise = T.replace (" at " <> recordSha record) "" named
  where
    named = oneLine (recordRepo record)

-- | How a run ended, in the comment's words: its exit, whether its time
-- limit ended it, and its test counts.
runText :: RunRecord -> Text
runText record = end <> (if recordTimedOut record then ", timed out" else "") <> counts
  where
    end = case recordExit record of
      Just n -> "exit " <> T.pack (show n)
      Nothing -> "no exit code"
    counts = case recordTests record of
      Nothing -> ""
      Just tests -> ", " <> testWords tests

-- | Where a run's log is: by name and digest, and whether the artifact
-- @dfreview-sandbox@ of the review's own run, whose page is linked, keeps
-- it. 'reviewLogs' names the logs the run folder holds, which it has from
-- that artifact; the sandbox job leaves out a log it could not fetch with
-- the sha256 the host signed. A review run outside GitHub Actions has no
-- such page, so only the log is named.
logWords :: ReviewData -> LogFile -> Text
logWords review logFile =
  " Log: `" <> name <> "`, sha256 `" <> T.take 12 (logSha256 logFile) <> "`" <> artifactWords <> "."
  where
    run = startRun (reviewStart review)
    name = logName logFile
    artifactWords = case runPage run of
      Nothing -> ""
      Just page -> ", " <> (if name `elem` reviewLogs review then "in" else "not in") <> " the artifact `dfreview-sandbox` of run [" <> T.pack (show (runId run)) <> "](" <> page <> ")"

-- | The page of the review's own run in GitHub Actions, whose artifacts
-- keep the test host's logs that the sandbox job could fetch; a run
-- outside GitHub Actions has none. The address is the bot's own, not the
-- team's, so the comment may link it.
runPage :: RunInfo -> Maybe Text
runPage run
  | runLocal run = Nothing
  | otherwise = Just ("https://github.com/" <> fundRepo <> "/actions/runs/" <> T.pack (show (runId run)))
