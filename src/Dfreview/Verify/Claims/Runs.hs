-- | Claims about runs of the test environment and about code checks: what a
-- run ended with, lines of its log, and what a check found. The records
-- come from the review; a run's log is read again and must match the
-- digest the host signed.
module Dfreview.Verify.Claims.Runs
  ( verifyRunResult
  , verifyRunLines
  , verifyCodeCheck
  ) where

import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Output.Counts (clean)
import Dfreview.Text (cut)
import Dfreview.Types.Check (Check (..), Status (..), TestCounts (..), countedTests, findingId, statusWords)
import Dfreview.Types.Claim (ClaimInput (..), Standing (..), Trust (..), VerifiedClaim)
import Dfreview.Types.Milestone (Target (..), contextTargets)
import Dfreview.Types.Sandbox (LogFile (..), RunRecord (..), networkWords, runText)
import Dfreview.Verify.Claims.Common
import Dfreview.Verify.Sources (Facts (..), Sources (..))

-- | What a run ended with: its exit, its test counts and the network it had,
-- and of a run that did not pass, that it failed or could not be verified.
verifyRunResult :: Sources -> Facts -> ClaimInput -> Text -> IO (Either Text VerifiedClaim)
verifyRunResult _ facts input runId = pure $ case runOf facts runId of
  Nothing -> Left ("no run " <> runId <> " in this review")
  Just record
    | not (runStarted record) -> Left ("run " <> runId <> " did not start, so it has no result to cite")
    | otherwise ->
        Right
          ( verified
              input
              Harness
              (runStanding facts record)
              (runSummary record)
              Nothing
              ["run " <> runId]
          )

-- | Lines of the log a run kept, at most 60.
verifyRunLines :: Sources -> Facts -> ClaimInput -> Text -> Int -> Int -> IO (Either Text VerifiedClaim)
verifyRunLines sources facts input runId from to = case runOf facts runId of
  Nothing -> pure (Left ("no run " <> runId <> " in this review"))
  Just record -> case recordLog record of
    Nothing -> pure (Left ("run " <> runId <> " did not start, so it has no log"))
    Just logFile -> do
      content <- sourceLog sources (logName logFile)
      pure $ case content of
        Nothing -> Left ("the log of run " <> runId <> " is not there with the digest the test host signed")
        Just text -> do
          -- a runner's colour codes would show in the quote as text such as [90m
          sliced <- clean <$> lineSlice from to text
          pure
            ( verified
                input
                Grantee
                Stated
                (linesWords from to <> " of the log of run " <> runId)
                (quoteText sliced)
                ["run " <> runId <> " log L" <> T.pack (show from) <> "-L" <> T.pack (show to)]
            )

-- | One code check, by the id the comment gives it. Its summary names
-- what the check is about after its rule and status and before what it
-- found, so that two checks of one rule read apart where a line names
-- both, and words cut to fit a link lose what it found first.
verifyCodeCheck :: Sources -> Facts -> ClaimInput -> Text -> IO (Either Text VerifiedClaim)
verifyCodeCheck _ facts input ident = pure $ case find ((== ident) . findingId) (factsChecks facts) of
  Nothing -> Left ("no code check with id " <> ident)
  Just check ->
    Right
      ( verified
          input
          (checkTrust check)
          (checkStanding check)
          (checkRule check <> " " <> statusWords (checkStatus check) <> " (" <> shortSubject (checkSubject check) <> "): " <> checkDetail check)
          Nothing
          (maybe ["code check " <> ident] (: []) (checkUrl check))
      )

-- | A check's subject in at most 44 characters, which is what the 80 of a
-- link's words leave after the longest rule and status. The addresses of
-- two files of one repository begin alike and end apart, so a longer
-- subject loses its middle.
shortSubject :: Text -> Text
shortSubject subject
  | T.length subject <= 44 = subject
  | otherwise = cut 20 subject <> T.takeEnd 24 subject

runOf :: Facts -> Text -> Maybe RunRecord
runOf facts runId = find ((== runId) . recordId) (factsRuns facts)

-- | A run can carry a Met only when it passed, counted tests or built the
-- code, and its commit was there when the report was posted.
runStanding :: Facts -> RunRecord -> Standing
runStanding facts record = case recordStatus record of
  Fail -> Failed
  Unverified -> Stated
  Pass
    | passedOrBuilt && beforeReport -> Observed
    | otherwise -> Stated
  where
    passedOrBuilt =
      maybe False (\tests -> countedTests tests > 0 && testsFailed tests == 0) (recordTests record)
        || buildCommand (recordCommand record)
    beforeReport = maybe False targetBeforeReport (runTarget facts record)

-- | The delivered commit a run was made at. A record names its run as the
-- plan does, @owner\/name at sha@, with a label such as @(Daml)@ after it
-- for some of a repository's own runs. A repository's name has no space
-- ("Dfreview.Sandbox.Shell" checks it), so the repository is the text
-- before the first space.
runTarget :: Facts -> RunRecord -> Maybe Target
runTarget facts record =
  find
    (\target -> T.toLower (targetRepo target) == T.toLower (T.takeWhile (/= ' ') (recordRepo record)) && targetSha target == recordSha record)
    (contextTargets (factsContext facts))

-- | One line: the command, its network and how it ended, as the run's line
-- has them. A run that did not pass says that it failed or could not be
-- verified right after its id, where words cut to fit a criterion's line
-- keep it.
runSummary :: RunRecord -> Text
runSummary record =
  T.intercalate ", " ["run " <> recordId record <> judged <> " (" <> recordCommand record <> ")", networkWords (recordNetwork record), runText record]
  where
    judged = if recordStatus record == Pass then "" else " " <> statusWords (recordStatus record)

-- | The rules whose pass shows the delivered work itself.
observingRule :: Text -> Bool
observingRule rule =
  rule `elem` ["MS-EVIDENCE", "MS-FILES", "MS-VERSION", "MS-NAMES", "MS-LICENSE", "MS-ONCHAIN"]

-- | A check can carry a Met only when it passed, at a commit the report
-- names, and when its rule observes the work rather than a report or a CI.
checkStanding :: Check -> Standing
checkStanding check = case checkStatus check of
  Fail -> Failed
  Pass
    | observes && not (checkAtGuess check) -> Observed
    | otherwise -> Stated
  Unverified -> Stated
  where
    observes = observingRule (checkRule check) || (checkRule check == "MS-RUN" && countedCheck check)

-- | Whether an MS-RUN check counted a test that passed and did not print
-- that it skipped.
countedCheck :: Check -> Bool
countedCheck check = maybe False (\tests -> countedTests tests > 0 && testsFailed tests == 0) (checkTests check)

-- | Who controls what a code check rests on.
checkTrust :: Check -> Trust
checkTrust check
  | checkRule check == "MS-RUN" = Harness
  | checkRule check `elem` ["MS-DELIVERY", "MS-CLAIM", "MS-CI"] = Grantee
  | otherwise = Independent
