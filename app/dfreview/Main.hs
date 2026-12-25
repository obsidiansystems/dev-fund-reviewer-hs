-- | The @dfreview@ command: one subcommand per job of a review, the whole
-- review on one machine, and the tools around it.
--
-- This program never writes to GitHub. The writer is @dfreview-write@.
module Main (main) where

import Control.Monad (forM_, join, void)
import Data.Aeson (encode)
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, defaultTimeLocale, getCurrentTime, parseTimeM)
import Data.Time.Calendar.Month (Month)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Dfreview.Artifact (Digests, Name)
import Dfreview.Config (findRoot)
import Dfreview.Config.Limits (Limits (..), ReviewLimits (..), loadLimits)
import Dfreview.Eval.Cli (evalCommand)
import Dfreview.Eval.Commands (heldOutNumbers)
import Dfreview.GitHub (newGitHub)
import Dfreview.Job.Assess (assessJob)
import Dfreview.Job.Env (Env, newEnv)
import Dfreview.Job.Evidence (evidenceJob)
import Dfreview.Job.Investigate (investigateJob)
import Dfreview.Job.Manifest (manifestJob)
import Dfreview.Job.Publish (publishDryRun)
import Dfreview.Job.Review (reviewChain)
import Dfreview.Job.Route (routeJob)
import Dfreview.Job.Sandbox (sandboxJob)
import Dfreview.Job.Start (StartOptions (..), startJob)
import Dfreview.Job.StaticAnalysis (staticAnalysisJob)
import Dfreview.Job.Verify (verifyJob)
import Dfreview.Json (readJsonFile)
import Dfreview.Marks (KindStats (..), MarkSummary (..))
import Dfreview.Marks.Issue (MarkEntry (..), describeMark, heldOutRefusal, marksOfComments)
import Dfreview.MonthlyTotals (costLines, readManifests)
import Dfreview.Trigger.Facts (FactOptions (..), Facts (..), botLoginFor, readFacts)
import Dfreview.Types.Findings (Findings)
import Dfreview.Types.People (FundLists (..))
import Dfreview.Types.Run (Mode (..), Trigger (..))
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Options.Applicative
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.IO (hSetEncoding, stderr, stdout)
import Text.Read (readMaybe)

main :: IO ()
main = do
  -- the comment holds characters that a machine with no UTF-8 locale cannot write
  setLocaleEncoding utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  join (customExecParser (prefs showHelpOnEmpty) (info (commands <**> helper) description))
  where
    description = progDesc "Milestone Review Bot for the Canton Development Fund"

commands :: Parser (IO ())
commands =
  hsubparser . mconcat $
    [ job "route" "Decide what an event of the Fund's repository starts (the events workflow)" (pure route)
    , job "start" "Decide whether a run goes on, and write start.json" (start <$> runFolder <*> startOptions)
    , job "collect" "Run requirements collection: gates, code checks, and evidence checklist policy, and write checks.json" (onFolder staticAnalysisJob <$> jobFolder)
    , job "evidence" "Check that the evidence is complete, and write evidence.json" (onFolder evidenceJob <$> jobFolder)
    , job "investigate" "The first model pass: draft verdicts, and the runs it asks for" (onFolder investigateJob <$> jobFolder)
    , job "sandbox" "Build and test the delivered code on this machine, unsigned" (onFolder (`sandboxJob` Nothing) <$> jobFolder)
    , job "assess" "The passes that read the runs and try to disprove each verdict" (assess <$> jobFolder <*> allowUnsigned)
    , job "verify" "Open every cited source again and write the comment; no model" (verify <$> jobFolder <*> allowUnsigned)
    , job "publish" "List what the writer would write; writes nothing" (onFolder publishDryRun <$> jobFolder <* dryRun)
    , job "manifest" "Write the record of the run from whatever it left" (onFolder manifestJob <$> jobFolder)
    , job "review" "Run a whole review on this machine and write nothing to GitHub" (review <$> optional runFolder <*> testEnvironment <*> startOptions <* dryRun)
    , job "marks" "Count the /wrong marks on the report of an issue, and list them" (marks <$> issueArgument <*> jsonLines)
    , job "costs" "Add up the reviews, builds and model spend of each month from run manifests, beside the monthly limits" (costs <$> manifestsFolder <*> optional monthOption)
    , job "check-findings" "Check a review step's findings file: print its first fault, or nothing" (checkFindings <$> strArgument (metavar "FILE" <> help "The file a review step wrote"))
    , job "eval" "The held-out eval: pool, draw, guard, sheets, score, gate" evalCommand
    ]
  where
    job name summary parser = command name (info parser (progDesc summary))

-- Running a job ----------------------------------------------------------

-- | A run folder with the digests given for the artifacts in it.
type JobFolder = (FilePath, Digests)

onFolder :: (Env -> IO a) -> JobFolder -> IO ()
onFolder run (dir, digests) = newEnv dir digests >>= void . run

route :: IO ()
route = do
  root <- findRoot
  gitHub <- newGitHub
  routeJob root gitHub

start :: FilePath -> StartOptions -> IO ()
start dir given = do
  options <- completeOptions given
  env <- newEnv dir mempty
  void (startJob env options)

assess :: JobFolder -> Bool -> IO ()
assess folder unsigned = onFolder (`assessJob` unsigned) folder

verify :: JobFolder -> Bool -> IO ()
verify folder unsigned = onFolder (`verifyJob` unsigned) folder

review :: Maybe FilePath -> Bool -> StartOptions -> IO ()
review givenDir withTestEnvironment given = do
  options <- completeOptions given
  let dir = fromMaybe ("out/review-" <> show (optIssue options) <> "-" <> show (optRunId options)) givenDir
  reviewChain dir withTestEnvironment options

-- | Fill in what the command line left out: the run's id and attempt from
-- the environment GitHub Actions sets (a local run takes the time as its
-- id), and the App's slug from @DFREVIEW_APP_SLUG@.
completeOptions :: StartOptions -> IO StartOptions
completeOptions options = do
  now <- getCurrentTime
  runId <- numberFrom "GITHUB_RUN_ID"
  attempt <- numberFrom "GITHUB_RUN_ATTEMPT"
  slug <- appSlug
  pure
    options
      { optRunId = if optRunId options /= 0 then optRunId options else fromMaybe (round (utcTimeToPOSIXSeconds now)) runId
      , optRunAttempt = if optRunAttempt options /= 1 then optRunAttempt options else fromMaybe 1 attempt
      , optAppSlug = if T.null (optAppSlug options) then slug else optAppSlug options
      }
  where
    numberFrom name = (>>= readMaybe) <$> lookupEnv name

-- | The App's slug, which gives the bot's login.
appSlug :: IO Text
appSlug = maybe "dev-fund-reviewer" T.pack <$> lookupEnv "DFREVIEW_APP_SLUG"

marks :: Int -> Bool -> IO ()
marks issue asJsonLines = do
  heldOut <- heldOutNumbers
  forM_ (heldOutRefusal heldOut issue) (fail . T.unpack)
  root <- findRoot
  limits <- loadLimits root
  gitHub <- newGitHub
  now <- getCurrentTime
  botLogin <- botLoginFor <$> appSlug
  facts <-
    readFacts
      root
      gitHub
      FactOptions
        { factIssue = issue
        , factBotLogin = botLogin
        , factStartLabel = ""
        , factNow = now
        , factAsOf = Nothing
        , factMode = Review
        , factRunsPerDay = reviewRunsPerDay (limitsReview limits)
        }
  (summary, entries) <- either (fail . T.unpack) pure (marksOfComments (listsPeople (factsLists facts)) botLogin (factsGrantees facts) issue (factsComments facts))
  if asJsonLines
    then mapM_ (BL.putStr . (<> "\n") . encode) (filter (isJust . entryLine) entries)
    else do
      mapM_ (TIO.putStrLn . statsLine) (summaryKinds summary)
      mapM_ (TIO.putStrLn . describeMark) entries
  where
    statsLine stats =
      T.pack (show (statsKind stats))
        <> ": "
        <> T.pack (show (statsMarked stats))
        <> " of "
        <> T.pack (show (statsPosted stats))
        <> " lines marked wrong"

-- | Print what the runs of each month, or of the one asked for, add up to.
costs :: FilePath -> Maybe Month -> IO ()
costs dir month = do
  limits <- loadLimits =<< findRoot
  manifests <- readManifests dir
  mapM_ TIO.putStrLn (costLines (limitsMonth limits) month manifests)

-- | Print the first fault of a review step's findings file, with where it
-- is, and fail; print nothing when the file has the form of
-- @dfreview.findings/1@.
checkFindings :: FilePath -> IO ()
checkFindings path = do
  outcome <- readJsonFile path :: IO (Either Text Findings)
  case outcome of
    Left why -> TIO.putStrLn why >> exitFailure
    Right _ -> pure ()

-- Options ----------------------------------------------------------------

runFolder :: Parser FilePath
runFolder = strOption (long "dir" <> metavar "DIR" <> help "The run folder")

jobFolder :: Parser JobFolder
jobFolder = (,) <$> runFolder <*> (Map.fromList <$> many expectedDigest)

-- | @--expect checks=<sha256>@: the digest of an artifact the job reads.
-- The workflow gives digests in @DFREVIEW_DIGEST_<NAME>@ instead.
expectedDigest :: Parser (Name, Text)
expectedDigest = option (eitherReader parse) (long "expect" <> metavar "NAME=SHA256" <> help "The digest of an artifact the job reads")
  where
    parse text = case break (== '=') text of
      (name, '=' : digest) | Just artifact <- artifactNamed name -> Right (artifact, T.pack digest)
      _ -> Left "expected <artifact>=<sha256>, such as checks=0123..."
    artifactNamed name = lookup name [(map toLowerAscii (show artifact), artifact) | artifact <- [minBound .. maxBound]]
    toLowerAscii c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c

allowUnsigned :: Parser Bool
allowUnsigned = switch (long "allow-unsigned" <> help "Use a test result no host key signed; refused in GitHub Actions")

dryRun :: Parser ()
dryRun = flag' () (long "dry-run" <> help "Required: this command writes nothing to GitHub")

testEnvironment :: Parser Bool
testEnvironment = switch (long "sandbox" <> help "Build and test the delivered code on this machine; it runs third-party code")

jsonLines :: Parser Bool
jsonLines = switch (long "jsonl" <> help "Print one JSON line per mark that names a line of the report, in the prototype's marks.jsonl format, instead of the counts and the list")

issueArgument :: Parser Int
issueArgument = argument auto (metavar "ISSUE" <> help "The number of the milestone issue")

manifestsFolder :: Parser FilePath
manifestsFolder = strArgument (metavar "DIR" <> help "A folder with the manifest.json of each run, at any depth")

monthOption :: Parser Month
monthOption = option (maybeReader (parseTimeM False defaultTimeLocale "%Y-%m")) (long "month" <> metavar "YYYY-MM" <> help "Only this UTC month")

startOptions :: Parser StartOptions
startOptions =
  StartOptions
    <$> issueArgument
    <*> option (maybeReader triggerNamed) (long "trigger" <> metavar "TRIGGER" <> value ByManual <> help "report, report-edit, command, label, daily or manual")
    <*> optional (strOption (long "actor" <> metavar "LOGIN" <> help "Who started the run"))
    <*> optional (option auto (long "comment" <> metavar "ID" <> help "The comment that started the run"))
    <*> option (maybeReader modeNamed) (long "mode" <> metavar "MODE" <> value Review <> help "review or measure")
    <*> option auto (long "run-id" <> metavar "N" <> value 0 <> help "The workflow run; a local run gets the time as its id")
    <*> option auto (long "run-attempt" <> metavar "N" <> value 1)
    <*> strOption (long "app" <> metavar "SLUG" <> value "" <> help "The GitHub App's slug; DFREVIEW_APP_SLUG when not given")
    <*> optional (option (maybeReader (iso8601ParseM :: String -> Maybe UTCTime)) (long "as-of" <> metavar "TIME" <> help "See the issue only up to this time"))
  where
    triggerNamed = flip lookup [("report", ByReport), ("report-edit", ByReportEdit), ("command", ByCommand), ("label", ByLabel), ("daily", ByDaily), ("manual", ByManual)]
    modeNamed = flip lookup [("review", Review), ("measure", Measure)]
