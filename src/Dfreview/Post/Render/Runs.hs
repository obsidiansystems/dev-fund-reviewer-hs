-- | The @### Runs@ section: one line per run of the test host's accepted
-- result, with its command, its commit, the network it had, how it ended
-- and where its log is.
module Dfreview.Post.Render.Runs (runsSection, runArtifact, runPage, runLink) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.Fingerprint (lineId)
import Dfreview.Post.Escape (codeOf, oneLine, plain)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Sandbox.Output.Counts (clean)
import Dfreview.Types.Check (Status (..), statusWords)
import Dfreview.Types.Run (RunInfo (..))
import Dfreview.Types.Sandbox (LogFile (..), RunRecord (..), SandboxResult (..), networkWords, runText)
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
    <> repoOf record
    <> ended
  where
    ended = case recordLog record of
      -- the host's own words, which can quote names the team chose
      Nothing -> ": " <> sentence (plain 400 (recordDetail record))
      Just logFile ->
        ", "
          <> networkWords (recordNetwork record)
          <> ": "
          <> sentence (runText record <> whyText record)
          <> logWords review logFile

-- | The repository of a run and its commit, cut short, for the run's line.
-- A record names the repository as the plan does, @owner\/name at sha@,
-- with a label such as @(Daml)@ after some, so the commit is left out of
-- that name. A run the host refused has no commit, and its name is the one
-- the model wrote, line breaks included.
repoOf :: RunRecord -> Text
repoOf record
  | T.null sha = codeOf named
  | otherwise = codeOf (T.replace (" at " <> sha) "" named) <> " at `" <> T.take 12 sha <> "`"
  where
    named = oneLine (recordRepo record)
    sha = recordSha record

-- | Why a run did not pass, after how it ended, in the host's words, which
-- can quote names the team chose. A build before the tests can fail a run
-- whose own command exited 0. A run that passed has no such words. The host
-- quotes a line of the log, whose colour codes would show as text such as
-- [31m, so they go first.
whyText :: RunRecord -> Text
whyText record = case recordStatus record of
  Pass -> ""
  status -> "; " <> statusWords status <> ": " <> plain 200 (clean (recordDetail record))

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
    name = logName logFile
    artifactWords = case runArtifact (startRun (reviewStart review)) "dfreview-sandbox" of
      Nothing -> ""
      Just artifact -> ", " <> (if name `elem` reviewLogs review then "in " else "not in ") <> artifact

-- | An artifact of the review's own run, by its name, with the page of that
-- run linked; a run outside GitHub Actions has no artifacts.
runArtifact :: RunInfo -> Text -> Maybe Text
runArtifact run name = (("the artifact `" <> name <> "` of ") <>) <$> runLink run

-- | The page of the review's own run in GitHub Actions, whose artifacts
-- keep the test host's logs that the sandbox job could fetch; a run
-- outside GitHub Actions has none. The address is the bot's own, not the
-- team's, so the comment may link it.
runPage :: RunInfo -> Maybe Text
runPage run
  | runLocal run = Nothing
  | otherwise = Just ("https://github.com/" <> fundRepo <> "/actions/runs/" <> T.pack (show (runId run)))

-- | The review's own run as the comment links it: its number, with its
-- page.
runLink :: RunInfo -> Maybe Text
runLink run = (\page -> "run [" <> T.pack (show (runId run)) <> "](" <> page <> ")") <$> runPage run
