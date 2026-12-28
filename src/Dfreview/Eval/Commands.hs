-- | The IO shells of @dfreview eval@: each reads the files a tool needs,
-- calls the pure function that decides, and writes or prints the result.
-- The option parsers stay in "Dfreview.Eval.Cli", so the commands read the
-- same here as they do from the command line.
module Dfreview.Eval.Commands
  ( runPool
  , runDraw
  , runGuard
  , runBlind
  , runReveal
  , runScore
  , runGate
  , heldOutNumbers
  ) where

import Control.Monad (filterM, forM, forM_)
import Data.Aeson (FromJSON, ToJSON)
import Data.ByteString qualified as BS
import Data.List (sort)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (getCurrentTime)
import Dfreview.Config (Root (..), findRoot, rootFile)
import Dfreview.Config.Limits (limitsTolerance, loadLimits)
import Dfreview.Eval.Beacon (quicknet, readBeacon, roundOneDayAfter)
import Dfreview.Eval.Composition (Composition (..), Measured (..), composition, countedLines, meetsComposition, ranOnLocalnet, sameIssueProblems)
import Dfreview.Eval.Draw
import Dfreview.Eval.Draw.Plan
import Dfreview.Eval.Draw.Pool
import Dfreview.Eval.Frame
import Dfreview.Eval.Gate
import Dfreview.Eval.Guard (Hit (..), guardRoot)
import Dfreview.Eval.Ledger (Ledger, ownGrantIssues, readLedger, teamIssues)
import Dfreview.Eval.Run (EvalRecord (..), cutoffProblem, evalRecordIssue, readRecord)
import Dfreview.Eval.Score
import Dfreview.Eval.Score.M1 (Count (..), M1Counts, M1Totals (..), m1Bar, m1Milestone, m1Totals)
import Dfreview.Eval.Sheet
import Dfreview.Eval.Sheet.Publication (commentPath, publicationOf)
import Dfreview.Eval.Sheet.Reveal
import Dfreview.GitHub (Comment, GitHub (..), describeError, ghGet, newGitHub)
import Dfreview.Http (newHttp)
import Dfreview.Json (encodePretty, readJsonFile)
import Dfreview.Types.Artifacts (AssessArtifact (..))
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))

-- Files -----------------------------------------------------------------

readJson :: FromJSON a => FilePath -> IO a
readJson path = readJsonFile path >>= either (fail . T.unpack) pure

writeJson :: ToJSON a => FilePath -> a -> IO ()
writeJson path x = BS.writeFile path (encodePretty x)

frameOf :: IO Frame
frameOf = do
  root <- findRoot
  readFrame (rootFile root "eval/labels.json") >>= either (fail . T.unpack) pure

ledgerOf :: IO Ledger
ledgerOf = do
  root <- findRoot
  readLedger (rootFile root "eval/exclusions.json") >>= either (fail . T.unpack) pure

readRun :: FilePath -> IO EvalRecord
readRun dir = readRecord dir >>= either (fail . T.unpack) pure

numbers :: [Int] -> Text
numbers = T.intercalate ", " . map (T.pack . show)

-- Pool ------------------------------------------------------------------

-- | Print the eligible issues of each stratum and the sizes.
runPool :: IO ()
runPool = do
  frame <- frameOf
  ledger <- ledgerOf
  let p = pool defaultPlan frame ledger
  TIO.putStrLn ("accepted: " <> numbers (map frameIssueNumber (poolAccepted p)))
  TIO.putStrLn ("sent-back: " <> numbers (map frameIssueNumber (poolSentBack p)))
  case sizes defaultPlan Sizes{sizesAccepted = length (poolAccepted p), sizesSentBack = length (poolSentBack p)} of
    Right z -> TIO.putStrLn ("sizes: " <> T.pack (show (sizesAccepted z)) <> " accepted, " <> T.pack (show (sizesSentBack z)) <> " sent back")
    Left why -> TIO.putStrLn ("sizes: the draw stops: " <> why)
  mapM_ (TIO.putStrLn . refusedLine) (poolRefused p)
  where
    refusedLine r =
      "#"
        <> T.pack (show (refusedNumber r))
        <> ": "
        <> refusalName (refusedReason r)
        <> maybe "" ((", " <>) . T.intercalate ", ") (refusedDetail r)

-- Draw ------------------------------------------------------------------

-- | Print the draw for a seed, or for the beacon round one day after a
-- merge time. Given a file, write the draw there too, as
-- @eval/heldout.json@ holds it.
runDraw :: Maybe Text -> Maybe Text -> Maybe FilePath -> IO ()
runDraw mseed mmerged out = case (mseed, mmerged) of
  (Just seed, _) -> printDraw seed
  (_, Just merged) -> do
    at <- maybe (fail "not an ISO time with Z or an offset") pure (parseInstant merged)
    http <- newHttp 4096
    readBeacon http quicknet (roundOneDayAfter quicknet at) >>= either (fail . T.unpack) printDraw
  _ -> fail "give --seed or --merged-at"
  where
    printDraw seed = do
      frame <- frameOf
      ledger <- ledgerOf
      case draw seed frame ledger of
        Left why -> fail (T.unpack why)
        Right held -> do
          TIO.putStrLn ("seed: " <> heldOutSeed held)
          TIO.putStrLn ("sizes: " <> T.pack (show (sizesAccepted (heldOutSizes held))) <> " accepted, " <> T.pack (show (sizesSentBack (heldOutSizes held))) <> " sent back")
          TIO.putStrLn ("held out, accepted: " <> numbers (heldOutAccepted held))
          TIO.putStrLn ("held out, sent-back: " <> numbers (heldOutSentBack held))
          TIO.putStrLn ("guard: " <> numbers (heldOutGuard held))
          TIO.putStrLn ("order, accepted: " <> numbers (heldOutOrderAccepted held))
          TIO.putStrLn ("order, sent-back: " <> numbers (heldOutOrderSentBack held))
          forM_ out (`writeJson` held)

-- Guard -----------------------------------------------------------------

-- | Fail, listing every hit, if a held-out number appears in what the bot
-- learns from. With no draw yet there is nothing to guard.
runGuard :: Maybe FilePath -> Maybe FilePath -> IO ()
runGuard given root = do
  base <- findRoot
  let path = fromMaybe (rootFile base "eval/heldout.json") given
  exists <- doesFileExist path
  if not exists
    then TIO.putStrLn ("guard: there is no draw at " <> T.pack path <> " yet; nothing to guard")
    else do
      held <- readJson path :: IO HeldOut
      outcome <- guardRoot (fromMaybe (rootPath base) root) (Set.fromList (heldOutGuard held))
      case outcome of
        Left why -> TIO.putStrLn why >> exitWith (ExitFailure 2)
        Right [] -> TIO.putStrLn "guard: no held-out issue in the folders the bot learns from"
        Right hits -> mapM_ (TIO.putStrLn . hitLine) hits >> exitWith (ExitFailure 1)
  where
    rootPath (Root r) = r
    hitLine h =
      T.pack (hitFile h) <> ":" <> T.pack (show (hitLine h)) <> "  #" <> T.pack (show (hitNumber h)) <> "  (" <> hitMatch h <> ")"

-- Sheets ----------------------------------------------------------------

-- | Write step 1 from a run folder: no verdict, checks or notes of the
-- bot's are in it.
runBlind :: FilePath -> FilePath -> IO ()
runBlind dir out = do
  rec <- readRun dir
  input <- either (fail . T.unpack) pure (blindInputOf rec)
  frame <- frameOf
  salt <- newSalt
  writeJson out (blindSheet salt input (stratumOfFrame frame (evalRecordIssue rec)) [])

-- | Print the sha256 of a complete step 1 to publish. Given the comment
-- that published it, the run folder and where step 2 goes, write step 2
-- from step 1 and the run's own lines instead.
runReveal :: FilePath -> Maybe (Text, FilePath, FilePath) -> IO ()
runReveal step1Path published = do
  step1 <- readJson step1Path
  case published of
    Nothing -> case step1Gaps step1 of
      [] -> TIO.putStrLn ("Post the sha256 of step 1, " <> step1Hash step1 <> ", in a comment on GitHub, then reveal with --published and the comment's address, and with --run and --out.")
      gaps -> fail (T.unpack ("step 1 is not complete:\n  " <> T.intercalate "\n  " gaps))
    Just (url, dir, out) -> do
      rec <- readRun dir
      comment <- readComment url
      now <- getCurrentTime
      publication <- either (fail . T.unpack) pure (publicationOf step1 url comment)
      step2 <- either (fail . T.unpack) pure (revealSheet step1 publication rec now [])
      writeJson out step2

-- | A comment on GitHub, read from its address without a token, as anyone
-- reads it: a comment that only a token can read shows nobody the hash.
readComment :: Text -> IO Comment
readComment url = do
  path <- maybe (fail ("not the address of a comment on GitHub: " <> T.unpack url)) pure (commentPath url)
  gh <- newGitHub
  ghGet gh{gitHubToken = Nothing} path >>= either (fail . T.unpack . describeError) pure

stratumOfFrame :: Frame -> Int -> Maybe Stratum
stratumOfFrame frame n = case [i | i <- frameIssues frame, frameIssueNumber i == n] of
  (i : _) -> case frameIssueLabel i of
    Just LabelAccepted -> Just Accepted
    Just LabelSentBack -> Just SentBack
    _ -> Nothing
  [] -> Nothing

-- Score -----------------------------------------------------------------

-- | Score one run folder per issue against the sheets, write the summary,
-- and print the figures the teams read.
runScore :: FilePath -> FilePath -> FilePath -> IO ()
runScore runsDir sheetsDir out = do
  frame <- frameOf
  ledger <- ledgerOf
  let p = pool defaultPlan frame ledger
      weights = Weights{weightsAccepted = length (poolAccepted p), weightsSentBack = length (poolSentBack p)}
  dirs <- subdirs runsDir
  (scores, runs, revealed) <- unzip3 <$> forM dirs (scoreOne frame ledger sheetsDir)
  case sameIssueProblems runs of
    [] -> pure ()
    bad -> fail (T.unpack (T.intercalate "; " bad))
  heldOut <- heldOutNumbers
  let lineCounts = catMaybes revealed
      -- a run with no second sheet at all is the held-out evaluation, not the measurement
      made
        | null lineCounts = Nothing
        | otherwise = Just (composition (ownGrantIssues ledger) (teamIssues ledger) heldOut runs)
      m1 = m1Totals . (`countedLines` lineCounts) <$> made
      summary = (summarizeWithM1 m1 weights scores){summaryComposition = made}
  writeJson out summary
  report summary

-- | The held-out issues with their twins, when the draw has been made.
heldOutNumbers :: IO (Maybe (Set.Set Int))
heldOutNumbers = do
  root <- findRoot
  let path = rootFile root "eval/heldout.json"
  exists <- doesFileExist path
  if exists
    then Just . Set.fromList . heldOutGuard <$> readJson path
    else pure Nothing

-- | Whether a run folder shows a step that ran on a LocalNet: the test
-- host's result, when the assess job accepted it.
localnetRanIn :: FilePath -> IO Bool
localnetRanIn dir = do
  let assessPath = dir </> "assess.json"
      sandboxPath = dir </> "sandbox.json"
  present <- (&&) <$> doesFileExist assessPath <*> doesFileExist sandboxPath
  if not present
    then pure False
    else do
      assess <- readJsonFile assessPath
      signed <- readJsonFile sandboxPath
      pure $ case (assess, signed) of
        (Right accepted, Right result) -> isNothing (assessSandboxRefused accepted) && ranOnLocalnet result
        _ -> False

-- | Score one run folder against its sheets. Gives the score of its
-- verdicts, what the measurement's composition reads of it, and, when it has
-- a second sheet, that with the counts of its lines.
scoreOne :: Frame -> Ledger -> FilePath -> FilePath -> IO (MilestoneScore, Measured, Maybe (Measured, M1Counts))
scoreOne frame ledger sheetsDir dir = do
  rec <- readRun dir
  let issue = evalRecordIssue rec
      delivered = listToMaybe [deliveryAt d | i <- frameIssues frame, frameIssueNumber i == issue, Just d <- [frameIssueDelivery i]]
  step1 <- readSheet sheetsDir issue "step1" >>= maybe (fail ("no step1 sheet for issue " <> show issue)) pure
  forM_ (cutoffProblem delivered (step1Cutoff step1) rec) (fail . T.unpack)
  step2 <- readSheet sheetsDir issue "step2"
  counts <- case step2 of
    Nothing -> pure Nothing
    Just reveal -> Just <$> either (fail . T.unpack) pure (m1Milestone step1 reveal rec)
  localnet <- localnetRanIn dir
  let measured =
        Measured
          { measuredIssue = issue
          , measuredMilestone = milestoneKey frame ledger issue
          , measuredRevealed = isJust counts
          , measuredLocalnet = localnet
          , measuredStarter = recordStarter rec
          , measuredTeamStaff = recordTeamStaff rec
          }
  pure (scoreMilestone step1 rec, measured, (measured,) <$> counts)

readSheet :: FromJSON a => FilePath -> Int -> String -> IO (Maybe a)
readSheet base issue name = do
  let candidates = [base </> show issue </> (name <> ".json"), base </> (show issue <> "." <> name <> ".json")]
  found <- filterM doesFileExist candidates
  case found of
    (path : _) -> Just <$> readJson path
    [] -> pure Nothing

subdirs :: FilePath -> IO [FilePath]
subdirs dir = do
  entries <- listDirectory dir
  fmap (map (dir </>) . sort) (filterM (doesDirectoryExist . (dir </>)) entries)

report :: Summary -> IO ()
report s = do
  TIO.putStrLn ("agreement, accepted: " <> rateText (summaryAccepted s))
  TIO.putStrLn ("agreement, sent-back: " <> rateText (summarySentBack s))
  TIO.putStrLn ("agreement, overall: " <> maybe "not computable" percent (summaryOverall s))
  let (k, n) = summaryCaught s
  TIO.putStrLn ("caught " <> T.pack (show k) <> " of " <> T.pack (show n) <> " sent-back milestones")
  case summaryM1 s of
    Nothing -> TIO.putStrLn "Milestone 1: not scored (no step-2 sheets)"
    Just t ->
      TIO.putStrLn
        ( "Milestone 1: "
            <> countText (m1TotalsAll t)
            <> " correct, "
            <> (if m1TotalsMeetsBar t then "meets" else "does not meet")
            <> " the "
            <> percent m1Bar
            <> " bar"
        )
  case summaryComposition s of
    Nothing -> pure ()
    Just made -> do
      TIO.putStrLn
        ( "measurement: own delivery "
            <> T.pack (show (length (compositionOwn made)))
            <> ", other grants "
            <> T.pack (show (length (compositionOther made)))
            <> ", of which with LocalNet steps the bot ran "
            <> T.pack (show (length (compositionLocalnet made)))
            <> ": "
            <> (if meetsComposition made then "enough" else "not enough")
            <> " for the Milestone 1 row"
        )
      mapM_ (TIO.putStrLn . ("  " <>)) (compositionProblems made)
  where
    rateText m = maybe "no criteria" (\r -> percent r <> " (" <> T.pack (show (metricsAgree m)) <> " of " <> T.pack (show (metricsCriteria m)) <> ")") (metricsRate m)
    countText c = T.pack (show (countCorrect c)) <> " of " <> T.pack (show (countTotal c))
    percent r = T.pack (show (fromIntegral (round (r * 1000) :: Int) / 10 :: Double)) <> "%"

-- Gate ------------------------------------------------------------------

-- | Hold a summary to the baseline, and ask for a score where a change
-- needs one. Exit 0 when there is nothing to hold, 1 on a fail or a
-- missing needed score, 2 when the two do not compare.
runGate :: FilePath -> Maybe FilePath -> [FilePath] -> IO ()
runGate summaryPath given changedFiles = do
  root <- findRoot
  let baselinePath = fromMaybe (rootFile root "eval/baseline.json") given
  hasBaselineFile <- doesFileExist baselinePath
  baseline <- if hasBaselineFile then baselineFileBaseline <$> readJson baselinePath else pure Nothing
  case baseline of
    Nothing -> TIO.putStrLn ("gate: no baseline in " <> T.pack baselinePath <> " yet; nothing to hold this score to")
    Just b -> do
      changed <- concat <$> mapM changedPaths changedFiles
      if not (needsScore changed)
        then TIO.putStrLn "gate: no changed path needs a fresh score; nothing to hold"
        else do
          exists <- doesFileExist summaryPath
          if not exists
            then TIO.putStrLn ("gate: the change needs a fresh score, but " <> T.pack summaryPath <> " is missing") >> exitWith (ExitFailure 1)
            else do
              summary <- readJson summaryPath
              limits <- loadLimits root
              case toleranceGate (limitsTolerance limits) (Just b) summary of
                GatePass -> TIO.putStrLn "gate: the score is held to the baseline and passes"
                GateFail why -> mapM_ TIO.putStrLn why >> exitWith (ExitFailure 1)
                GateRefuse why -> mapM_ TIO.putStrLn why >> exitWith (ExitFailure 2)
  where
    changedPaths path = do
      text <- TIO.readFile path
      pure (filter (not . T.null) (map T.strip (T.lines text)))
