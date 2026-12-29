-- | Claims about runs of the test environment and about code checks: what a
-- run ended with, lines of its log, and what a check found. The records
-- come from the review; a run's log is read again and must match the
-- digest the host signed.
module Dfreview.Verify.Claims.Runs
  ( verifyRunResult
  , verifyRunLines
  , verifyCodeCheck
  , runOf
  , runLog
  ) where

import Data.List (find)
import Data.Maybe (fromMaybe, isJust, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Url (LinkKind (..), classifyLink, linkRepo)
import Dfreview.Config (ThirdParties (..))
import Dfreview.Sandbox.Output.Counts (clean)
import Dfreview.Text (cut)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..), TestCounts (..), countedTests, findingId, statusWords)
import Dfreview.Types.Claim (ClaimInput (..), Standing (..), Trust (..), VerifiedClaim)
import Dfreview.Types.Milestone (Target (..), contextRepos, contextTargets)
import Dfreview.Types.Sandbox (LogFile (..), RunRecord (..), networkWords, runText)
import Dfreview.Verify.Claims.Common
import Dfreview.Verify.Sources (Facts (..), Sources (..))
import Dfreview.Verify.Trust (nameNow, repoOwner)

-- | What a run ended with: its exit, its test counts and the network it had,
-- and of a run that did not pass, that it failed or could not be verified.
verifyRunResult :: Sources -> Facts -> ClaimInput -> Text -> IO (Either Text VerifiedClaim)
verifyRunResult _ facts input runId = pure $ case runOf facts runId of
  Nothing -> Left ("no run " <> runId <> " in this review")
  Just record
    | not (hasLog record) -> Left (noLog runId <> ", so it has no result to cite")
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

-- | Lines of the log a run kept, at most 'lineLimit'.
verifyRunLines :: Sources -> Facts -> ClaimInput -> Text -> Int -> Int -> IO (Either Text VerifiedClaim)
verifyRunLines sources facts input runId from to = case runOf facts runId of
  Nothing -> pure (Left ("no run " <> runId <> " in this review"))
  Just record -> do
    content <- runLog sources record
    pure $ do
      sliced <- lineSlice from to =<< content
      let summary = linesWords from to <> " of the log of run " <> runId
          -- a runner's colour codes would show in the quote as text such as
          -- [90m and take up its room, so they go before it is cut
          quote = quoteText (clean sliced)
      pure (verified input Grantee Stated summary quote ["run " <> runId <> " log " <> linesAnchor from to])

-- | One code check, by the id the comment gives it. Its summary names
-- what the check is about after its rule and status and before what it
-- found, so that two checks of one rule read apart where a line names
-- both, and words cut to fit a link lose what it found first.
verifyCodeCheck :: Sources -> Facts -> ClaimInput -> Text -> IO (Either Text VerifiedClaim)
verifyCodeCheck sources facts input ident = case find ((== ident) . findingId) (factsChecks facts) of
  Nothing -> pure (Left ("no code check with id " <> ident))
  Just check -> do
    trust <- checkTrust sources facts check
    pure
      ( Right
          ( verified
              input
              trust
              (checkStanding facts trust check)
              (checkRule check <> " " <> statusWords (checkStatus check) <> " (" <> shortSubject (checkSubject check) <> "): " <> checkDetail check)
              Nothing
              (maybe ["code check " <> ident] (: []) (checkUrl check))
          )
      )

-- | A check's subject in at most 44 characters, which is what the 80 of a
-- link's words leave after the longest rule and status. The addresses of
-- two files of one repository begin alike and end apart, so a longer
-- subject loses its middle.
shortSubject :: Text -> Text
shortSubject subject
  | T.length subject <= 44 = subject
  | otherwise = cut 20 subject <> T.takeEnd 24 subject

-- | The record of a run of this review, by its id.
runOf :: Facts -> Text -> Maybe RunRecord
runOf facts runId = find ((== runId) . recordId) (factsRuns facts)

-- | The log of a run, or why it cannot be read.
runLog :: Sources -> RunRecord -> IO (Either Text Text)
runLog sources record = case recordLog record of
  Nothing -> pure (Left (noLog runId))
  Just logFile -> maybe (Left notThere) Right <$> sourceLog sources (logName logFile)
  where
    runId = recordId record
    notThere = "the log of run " <> runId <> " is not there with the digest the test host signed"

-- | What is said of a run whose record has no log, by its id.
noLog :: Text -> Text
noLog runId = "run " <> runId <> " has no log"

-- | A run can carry a Met only when it passed, counted tests or built the
-- code, and its commit was there by the report's last change.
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
-- before the first space. A run that installs the claimed package versions
-- names their registry there and has no commit.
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
  T.intercalate
    ", "
    [ "run " <> recordId record <> judged <> " (" <> recordCommand record <> ")"
    , networkWords (recordNetwork record)
    , runText record
    ]
  where
    judged = case recordStatus record of
      Pass -> ""
      status -> " " <> statusWords status

-- | The rules whose pass shows the delivered work itself.
observingRule :: Text -> Bool
observingRule rule =
  rule `elem` ["MS-EVIDENCE", "MS-FILES", "MS-VERSION", "MS-NAMES", "MS-LICENSE", "MS-ONCHAIN"]

-- | A check can carry a Met only when it passed, when every delivered
-- commit it read is one the report names and was there by the report's last
-- change, and when its rule observes the work rather than a report or a CI.
-- A link check observes the work only in the delivered code, on a page
-- that only a known third party can write, or in a pull request that such
-- a party merged by the day of the report.
checkStanding :: Facts -> Trust -> Check -> Standing
checkStanding facts trust check = case checkStatus check of
  Fail -> Failed
  Pass
    | observes && not (checkAtGuess check) && beforeReport -> Observed
    | otherwise -> Stated
  Unverified -> Stated
  where
    observes =
      (observingRule (checkRule check) && trust == Independent)
        || (checkRule check == "MS-RUN" && countedCheck check)
    beforeReport = all targetBeforeReport (checkTargets facts check)

-- | The rules of 'observingRule' whose checks read no delivered commit: a
-- package version is on its registry, and an update ID on the Scan.
rulesWithoutCommit :: [Text]
rulesWithoutCommit = ["MS-VERSION", "MS-ONCHAIN"]

-- | The delivered commits a check read: for a link, the one of the
-- delivered repository it points into, if any; none for a package version
-- or an update ID, which no delivered tree holds; for a check whose subject
-- is a delivered repository, that one; and for any other check, such as
-- the paths the report names, every one, since any delivered tree may hold
-- what it read.
checkTargets :: Facts -> Check -> [Target]
checkTargets facts check
  | checkRule check == "MS-EVIDENCE" = maybeToList (linkRepo (classifyLink (checkSubject check)) >>= targetOf facts)
  | checkRule check `elem` rulesWithoutCommit = []
  | otherwise = maybe (contextTargets (factsContext facts)) (: []) (targetOf facts (checkSubject check))

-- | Whether an MS-RUN check counted a test that passed and did not print
-- that it skipped.
countedCheck :: Check -> Bool
countedCheck check = maybe False (\tests -> countedTests tests > 0 && testsFailed tests == 0) (checkTests check)

-- | Who controls what a code check rests on.
checkTrust :: Sources -> Facts -> Check -> IO Trust
checkTrust sources facts check
  | checkRule check == "MS-RUN" = pure Harness
  | checkRule check `elem` ["MS-DELIVERY", "MS-CLAIM", "MS-CI"] = pure Grantee
  | checkRule check == "MS-EVIDENCE" = linkTrust sources facts check
  | otherwise = pure Independent

-- | Who controls what a link check rests on: the delivered commit for a link
-- into the delivered code, that party's merge for a pull request merged by the
-- day of the report in a known third party's repository, and for any other
-- link the page at its
-- address and, when it opened as a page on the web, at the one that answered
-- after redirects. A link that opens on a host that answers every path with
-- its home page shows only that the host is up, so that host is no third
-- party's here. GitHub's API answers a repository that moved at its old name,
-- so a file, a release or a merged pull request that the API answered for
-- rests as well on the account the repository is in now.
linkTrust :: Sources -> Facts -> Check -> IO Trust
linkTrust sources facts check = case classifyLink cited of
  LinkBlob repo _ _
    | isDelivered repo -> pure Independent
    | otherwise -> pageIn repo
  -- a tree link with no path is a link to the repository itself, and so is
  -- one whose path is the rest of its branch's name, which its check tells
  LinkTree repo _ path | not (T.null path) && checkCode check /= Just WholeRepository && isDelivered repo -> pure Independent
  LinkPull repo _ | checkStatus check == Pass && mergedInTime && known repo -> knownNow repo
  LinkRelease repo _ -> pageIn repo
  _ -> page
  where
    -- a link check's subject is the address the report cites
    cited = checkSubject check
    linkFacts = facts{factsThirdParties = parties{thirdPartyHosts = filter (`notElem` thirdPartyEveryPath parties) (thirdPartyHosts parties)}}
    parties = factsThirdParties facts
    isDelivered repo = isJust (targetOf facts repo)
    -- the check of a pull request closed unmerged passes where the report
    -- says so, and that of one merged after the day of the report passes too
    mergedInTime = checkCode check /= Just ClosedUnmerged && checkCode check /= Just MergedAfterReport
    page = pageTrust sources linkFacts cited (fromMaybe cited (checkUrl check))
    pageIn repo = do
      trust <- page
      if trust == Independent then knownNow repo else pure trust
    -- a known third party's repository; the team can write in an account
    -- that holds delivered code
    known repo =
      owner `elem` thirdPartyOwners parties
        && owner `notElem` map repoOwner (contextRepos (factsContext facts))
      where
        owner = repoOwner repo
    knownNow repo = do
      now <- nameNow sources repo
      pure (if maybe False known now then Independent else Web)
