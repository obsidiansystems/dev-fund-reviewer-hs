-- | The @### Runs@ section: whose runs these are, then one line per run of
-- the test host's accepted result, with its command, its commit, the line
-- of the team's it follows, the network it had, how it ended, where its log
-- is and, when it did not pass, which verdicts cite it.
module Dfreview.Post.Render.Runs (runsSection, runArtifact) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Fingerprint (lineId)
import Dfreview.Post.Escape (codeOf, oneLine, plain)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Sandbox.Output.Counts (clean)
import Dfreview.Text (sentenceList)
import Dfreview.Types.Artifacts (InvestigateArtifact (..), StaticAnalysisArtifact (..))
import Dfreview.Types.Check (Status (..), statusWords)
import Dfreview.Types.Claim (ClaimInput (..), SpecDoc (..), VerifiedClaim (..))
import Dfreview.Types.Milestone (commentName, commentWithId)
import Dfreview.Types.Run (RunInfo, runLink)
import Dfreview.Types.Sandbox (LogFile (..), Network (..), RunRecord (..), SandboxResult (..), networkWords, runText)
import Dfreview.Types.Verdict (ItemVerdict (..))
import Dfreview.Types.Writes (StartArtifact (..))
import Dfreview.Verify.Claims.Common (fileLinesWords)

-- | The section, as lines. A review with no runs has no section.
runsSection :: Int -> ReviewData -> Rechecked -> [Text]
runsSection issue review rechecked = case maybe [] resultRuns (reviewResult review) of
  [] -> []
  runs -> ["### Runs", "", lead, ""] <> map (runLine issue review rechecked) runs <> [""]
  where
    lead = "The review's own runs in its test environment, which does not provide Docker. The exit is that of the last command that ran, and 0 means that it reported no error."

-- | One run's line: its id, its command and its commit when it has them,
-- the line its step cites, the network it had, how it ended, its counts,
-- where its log is and, when it did not pass, which verdicts cite it. A run
-- with no log says why in place of the network and the rest.
runLine :: Int -> ReviewData -> Rechecked -> RunRecord -> Text
runLine issue review rechecked record =
  "- `"
    <> lineId issue "run" (recordId record)
    <> "` Run "
    <> plain 64 (recordId record)
    <> (if T.null (recordCommand record) then "" else ", " <> codeOf (recordCommand record))
    <> " on "
    <> repoOf record
    <> stepWords review record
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
          <> citedWords rechecked record

-- | The repository of a run and its commit, cut short, for the run's line.
-- A record names the repository as the plan does, @owner\/name at sha@,
-- with a label such as @(Daml)@ after some, so the commit is left out of
-- that name. A run the host refused has no commit, and its name is the one
-- the model wrote, line breaks included. A run that installs the claimed
-- package versions has no commit either, and its name is their registry
-- and the versions.
repoOf :: RunRecord -> Text
repoOf record
  | T.null sha = codeOf named
  | otherwise = codeOf (T.replace (" at " <> sha) "" named) <> " at `" <> T.take 12 sha <> "`"
  where
    named = oneLine (recordRepo record)
    sha = recordSha record

-- | The line of the team's that a run follows, after its commit, or nothing
-- for a run that cites none: the bot's own, and one without arguments.
stepWords :: ReviewData -> RunRecord -> Text
stepWords review record = maybe "" (", citing " <>) (named =<< step)
  where
    step = Map.lookup (recordId record) . investigateSteps =<< reviewInvestigate review
    context = checksContext (reviewChecks review)
    named = \case
      TextAtRef _ path from to -> Just (codeOf (oneLine (T.pack path)) <> " " <> fileLinesWords path from to)
      ReportText ident _ _ -> commentName context <$> commentWithId context ident
      SpecText ProposalText _ _ -> Just "the proposal"
      _ -> Nothing

-- | Why a run did not pass, after how it ended, in the host's words, which
-- can quote names the team chose. A build before the tests can fail a run
-- whose own command exited 0. Of the runs that passed, only one that ended
-- with its fetch has such words: why it built and tested nothing. The host
-- quotes a line of the log, whose colour codes would show as text such as
-- [31m, so they go first. 800 characters hold three failed tests with their
-- errors and the names of three packages that count as failed tests.
whyText :: RunRecord -> Text
whyText record = case recordStatus record of
  Pass
    | recordNetwork record == PackageSources -> "; " <> why
    | otherwise -> ""
  status -> "; " <> statusWords status <> ": " <> why
  where
    why = plain 800 (clean (recordDetail record))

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

-- | What rests on a run that did not pass, after its log: the criteria whose
-- verdicts cite its outcome or its log, or that no verdict cites it. A comment
-- without verdicts says neither.
citedWords :: Rechecked -> RunRecord -> Text
citedWords Rechecked{recheckedVerdicts = verdicts, recheckedClaims = claims} RunRecord{recordId = run, recordStatus = status}
  | status == Pass || null verdicts = ""
  | null citing = " No verdict cites this run."
  | otherwise = " See " <> sentenceList citing <> "."
  where
    citing = [verdictItem v | v <- verdicts, any (`Map.member` onRun) (verdictClaims v)]
    onRun = Map.filter (names . claimInput) claims
    names = \case
      RunResult cited -> cited == run
      RunLines cited _ _ -> cited == run
      _ -> False

-- | An artifact of the review's own run, by its name, with the page of that
-- run linked; a run outside GitHub Actions has no artifacts.
runArtifact :: RunInfo -> Text -> Maybe Text
runArtifact run name = (("the artifact `" <> name <> "` of ") <>) <$> runLink run
