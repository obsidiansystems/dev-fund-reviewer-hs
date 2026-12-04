-- | The checks job: everything the review decides without a model. It
-- reads the start, the issue and its comments, finds the delivery report,
-- resolves the delivered commits, unpacks the delivered code, and runs the
-- code checks and the gates. It writes @checks.json@ and ends a daily run
-- whose report is as the posted review read it.
module Dfreview.Job.Checks
  ( checksJob
  , asOfCutoff
  , atGuess
  , deliveryCheck
  , specChecks
  ) where

import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Artifact (Name (..), writeOutput)
import Dfreview.Checks.Attestations (attestationChecks)
import Dfreview.Checks.Delivered (deliveredTarget)
import Dfreview.Checks.Files (fileChecks)
import Dfreview.Checks.Hidden (hiddenChecks)
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.Links (linkChecks)
import Dfreview.Checks.Names (nameChecks)
import Dfreview.Checks.OnChain (onChainChecks)
import Dfreview.Checks.Report (laterComments, pickReport)
import Dfreview.Checks.Repos (capRepos, deliveredRepos, upstreamOwners)
import Dfreview.Checks.Usage (usageChecks)
import Dfreview.Checks.Versions (versionChecks)
import Dfreview.Config (check, fundRepo, limitsReads)
import Dfreview.Fingerprint (reportHash)
import Dfreview.Gates (GateEnv (..), runGates)
import Dfreview.GitHub (Comment (..), Issue (..), describeError, getComments, getIssue)
import Dfreview.Job.Env (Env (..), readInput, writeResult)
import Dfreview.Markdown (linkUrl, links, ownText)
import Dfreview.People (loadFundLists)
import Dfreview.Spec (loadSpec)
import Dfreview.Text (day, lower, plural, sentenceList)
import Dfreview.Types.Artifacts (ChecksArtifact (..), StartArtifact (..))
import Dfreview.Types.Check (Check (..), Severity (..), Status (..))
import Dfreview.Types.Gate (GateResult)
import Dfreview.Types.Milestone
  ( Context (..)
  , Criterion (..)
  , IssueRef (..)
  , IssueState (..)
  , Proposal (..)
  , ReportComment (..)
  , Spec (..)
  , SpecSource (..)
  , Target (..)
  , reportTime
  )
import Dfreview.Types.People (FundLists (..), People (..))
import Dfreview.Types.Run (RunInfo (..), Trigger (..))
import Dfreview.Types.State (BotState (..))
import Dfreview.Workspace (openWorkspace, workspaceProblems)
import System.FilePath ((</>))

-- | The checks of one run folder: read @start.json@, run the code checks
-- and the gates, write @checks.json@. A check that cannot read gives an
-- unverified check; the job throws only when its inputs cannot be read.
checksJob :: Env -> IO ChecksArtifact
checksJob env = do
  start <- readInput env Start
  issue <- readIssueOr env (startIssue start)
  allComments <- readCommentsOr env (startIssue start)
  let (comments, cutoffNotes) = asOfCutoff (startAsOf start) allComments
      grantees = map lower (startGrantees start)
      isGrantee = (`elem` grantees)
  spec <- loadSpec (envGitHub env) (startAsOf start) issue
  let reports = pickReport isGrantee issue comments
      reportLinks = concatMap linksOfReport reports
      reportText = T.intercalate "\n\n" (map reportBody reports)
      reportAt = reportTimeOf reports issue
      repos =
        capRepos
          (limitsReads (envLimits env))
          (deliveredRepos upstreamOwners (proposalTextOf spec) (issueBody issue) reportLinks grantees)
  delivered <- forM repos (deliveredOf env reportAt reportLinks reportText reports)
  let targets = [target | (Just target, _) <- delivered]
      msRefChecks = map snd delivered
      context =
        Context
          { contextIssue = issueRefOf issue
          , contextSpec = spec
          , contextDelivery = reports
          , contextLater = laterComments isGrantee reports comments
          , contextTargets = targets
          }
  workspace <- openWorkspace (envHttp env) (envDir env </> "workspace") targets
  let input =
        CheckInput
          { inputRules = envRules env
          , inputLimits = limitsReads (envLimits env)
          , inputGitHub = envGitHub env
          , inputHttp = envHttp env
          , inputContext = context
          , inputWorkspace = workspace
          , inputGrantees = grantees
          }
  (gates, gateNotes) <- gateResults env start issue allComments spec reports
  ioChecks <- readChecks input
  let allChecks =
        deliveryCheck reports
          <> specChecks spec
          <> msRefChecks
          <> hiddenChecks input
          <> usageChecks input
          <> ioChecks
      markedChecks = map (atGuess targets) allChecks
      hash = reportHash (startIssue start) (issueBody issue) reports
      notes =
        cutoffNotes
          <> noReportNote reports
          <> gateNotes
          <> map problemNote (workspaceProblems workspace)
          <> guessNotes targets
      artifact =
        ChecksArtifact
          { checksContext = context
          , checksChecks = markedChecks
          , checksGates = gates
          , checksNotes = notes
          , checksReportHash = hash
          , checksUnchanged = isUnchanged start hash
          }
  writeOutputs env artifact
  pure artifact

-- | A delivered repository with the commit the review takes as delivered,
-- and its MS-REF check. A repository whose commit could not be resolved
-- has no target: its check says so and no later check reads it.
deliveredOf :: Env -> UTCTime -> [Text] -> Text -> [ReportComment] -> Text -> IO (Maybe Target, Check)
deliveredOf env reportAt reportLinks reportText reports repo = do
  (target, msRef) <-
    deliveredTarget (envRules env) (envGitHub env) reportAt repo reportLinks reportText reports
  pure
    ( if T.null (targetSha target) then Nothing else Just target
    , msRef
    )

-- | The time the delivered work is held to: when the report was posted or
-- last changed. With no report, the issue's last change.
reportTimeOf :: [ReportComment] -> Issue -> UTCTime
reportTimeOf reports issue = case reports of
  [] -> issueUpdatedAt issue
  _ -> maximum (map reportTime reports)

-- | The code checks that read the web and the delivered code. If a group
-- of checks stops with an error, the review goes on, and one unverified
-- check under the group's rule says that the checks could not be run.
readChecks :: CheckInput -> IO [Check]
readChecks input =
  concat
    <$> sequence
      [ run "MS-EVIDENCE" "Links of the delivery report" (linkChecks input)
      , run "MS-FILES" "Files, license and CI" (fileChecks input)
      , run "MS-VERSION" "Package versions" (versionChecks input)
      , run "MS-NAMES" "Settings the README names" (nameChecks input)
      , run "MS-ONCHAIN" "Update IDs" (onChainChecks input)
      , run "AT-ATTEST" "Attestations and test logs" (attestationChecks input)
      ]
  where
    run rule subject checks = do
      outcome <- try checks
      pure $ case outcome of
        Right found -> found
        Left (problem :: SomeException) ->
          [ check (inputRules input) rule Unverified subject $
              "These checks could not be run: " <> T.takeWhile (/= '\n') (T.pack (displayException problem))
          ]

-- | The gates of the run, with a note when they are not run. A measurement
-- with a cutoff runs none, since the gates read the issue as it is now.
gateResults :: Env -> StartArtifact -> Issue -> [Comment] -> Spec -> [ReportComment] -> IO ([GateResult], [Text])
gateResults env start issue comments spec reports = case startAsOf start of
  Just _ ->
    pure
      ( []
      , ["The gates are not run for a measurement with a cutoff, since they read the issue as it is now."]
      )
  Nothing -> do
    (people, peopleNotes) <- readPeople env
    results <-
      runGates
        GateEnv
          { gateRoot = envRoot env
          , gateGitHub = envGitHub env
          , gateIssue = issue
          , gateComments = comments
          , gateSpec = spec
          , gateDelivery = reports
          , gateChampions = startChampions start
          , gateGrantees = startGrantees start
          , gatePeople = people
          }
    pure (results, peopleNotes)

-- | The people lists the gates read; when one cannot be read, empty lists
-- and a note saying so.
readPeople :: Env -> IO (People, [Text])
readPeople env = do
  answer <- loadFundLists (envGitHub env)
  pure $ case answer of
    Right lists -> (listsPeople lists, [])
    Left why ->
      ( People Map.empty
      , ["The people lists could not be read, so the gates ran with no listed reviewer: " <> why]
      )

-- | The note that says the issue holds no delivery report.
noReportNote :: [ReportComment] -> [Text]
noReportNote [] = ["The issue holds no delivery report."]
noReportNote _ = []

-- | Why a repository's delivered code could not be read.
problemNote :: (Text, Text) -> Text
problemNote (repo, why) =
  "The delivered code of " <> repo <> " could not be read: " <> why

-- | Whether a daily run that was not forced finds the report as the posted
-- review read it. A hash that is not known is never equal.
isUnchanged :: StartArtifact -> Text -> Bool
isUnchanged start hash =
  runTrigger (startRun start) == ByDaily
    && not (runForce (startRun start))
    && stateReportHash (startState start) == Just hash

-- | Write @checks.json@ and the two outputs the workflow reads: whether the
-- report was found, and whether the run found nothing changed.
writeOutputs :: Env -> ChecksArtifact -> IO ()
writeOutputs env artifact = do
  _ <- writeResult env Checks artifact
  writeOutput "no_report" (if null (contextDelivery (checksContext artifact)) then "true" else "false")
  writeOutput "unchanged" (if checksUnchanged artifact then "true" else "false")

-- | The comments as the review sees them under a cutoff: the ones created
-- at or before it, and a note naming how many of those were edited after
-- it, whose edit the review does not read. Without a cutoff, all comments.
asOfCutoff :: Maybe UTCTime -> [Comment] -> ([Comment], [Text])
asOfCutoff Nothing comments = (comments, [])
asOfCutoff (Just cutoff) comments =
  (kept, editedNote)
  where
    kept = [c | c <- comments, commentCreatedAt c <= cutoff]
    edited = length [c | c <- kept, commentUpdatedAt c > cutoff]
    editedNote
      | edited == 0 = []
      | otherwise =
          [ plural edited "comment"
              <> " kept by the review "
              <> (if edited == 1 then "was" else "were")
              <> " edited after the cutoff, so the review does not read the edit."
          ]

-- | A check that failed at a commit the bot guessed says nothing sure of
-- the delivery: it is marked and turned unverified. A check names its
-- repository when the subject holds it; the checks of the delivered tree
-- name no repository, so they are marked when every target is a guess.
atGuess :: [Target] -> Check -> Check
atGuess targets c
  | checkStatus c /= Fail = c
  | checkAtGuess c = unverified c
  | namesGuessedRepo = unverified c {checkAtGuess = True}
  | checkRule c `elem` treeRules && everyTargetGuessed = unverified c {checkAtGuess = True}
  | otherwise = c
  where
    guessed = [targetRepo t | t <- targets, targetGuessed t]
    namesGuessedRepo = any (\repo -> lower repo `T.isInfixOf` lower (checkSubject c)) guessed
    everyTargetGuessed = not (null targets) && all targetGuessed targets
    unverified found = found {checkStatus = Unverified}

-- | The rules whose check reads the delivered tree at the target commit,
-- and so is a guess whenever every target is.
treeRules :: [Text]
treeRules = ["MS-FILES", "MS-LICENSE", "MS-CI", "MS-NAMES"]

-- | Why the review names repositories whose delivered version is not fixed.
guessNotes :: [Target] -> [Text]
guessNotes targets = case [targetRepo t | t <- targets, targetGuessed t] of
  [] -> []
  repos ->
    [ "The delivered version of "
        <> sentenceList repos
        <> " is not fixed by the delivery report, so the checks read the branch head at the report."
    ]

-- | The issue as the checks read it: its number, title, address, state and
-- body.
issueRefOf :: Issue -> IssueRef
issueRefOf issue =
  IssueRef
    { issueRefNumber = issueNumber issue
    , issueRefTitle = issueTitle issue
    , issueRefUrl = issueUrl issue
    , issueRefState = if issueOpen issue then Open else Closed
    , issueRefBody = issueBody issue
    }

-- | The links of one report comment, in the order its text holds them.
-- Links inside text the comment quotes from someone else are left out.
linksOfReport :: ReportComment -> [Text]
linksOfReport report = map linkUrl (links (ownText (reportBody report)))

-- | The proposal text the criteria were read from, if a proposal was read.
proposalTextOf :: Spec -> Text
proposalTextOf spec = maybe "" proposalText (specProposal spec)

-- | The issue as GitHub has it; the job cannot go on without it.
readIssueOr :: Env -> Int -> IO Issue
readIssueOr env issueNo = do
  answer <- getIssue (envGitHub env) fundRepo issueNo
  either (fail . T.unpack . describeError) pure answer

-- | The comments of the issue, oldest first; the job cannot go on without
-- them.
readCommentsOr :: Env -> Int -> IO [Comment]
readCommentsOr env issueNo = do
  answer <- getComments (envGitHub env) fundRepo issueNo
  either (fail . T.unpack . describeError) pure answer

-- | MS-DELIVERY: the delivery report is posted on the milestone issue.
deliveryCheck :: [ReportComment] -> [Check]
deliveryCheck [] =
  [ Check
      { checkRule = "MS-DELIVERY"
      , checkStatus = Unverified
      , checkSubject = "Delivery report"
      , checkDetail = "none found"
      , checkSeverity = Major
      , checkUrl = Nothing
      , checkLine = Nothing
      , checkCode = Nothing
      , checkAtGuess = False
      , checkTests = Nothing
      }
  ]
deliveryCheck (first : rest) =
  [ Check
      { checkRule = "MS-DELIVERY"
      , checkStatus = Pass
      , checkSubject = "Delivery report"
      , checkDetail =
          plural (length (first : rest)) "delivery comment"
            <> " by "
            <> sentenceList (map reportAuthor (first : rest))
            <> ", first on "
            <> day (reportCreatedAt first)
      , checkSeverity = Major
      , checkUrl = Just (reportUrl first)
      , checkLine = Nothing
      , checkCode = Nothing
      , checkAtGuess = False
      , checkTests = Nothing
      }
  ]

-- | MS-SPEC: the milestone's deliverables and acceptance criteria can be
-- read, with how many of each and where they were read from.
specChecks :: Spec -> [Check]
specChecks spec
  | null criteria = [unverifiedSpec]
  | otherwise =
      [ Check
          { checkRule = "MS-SPEC"
          , checkStatus = Pass
          , checkSubject = "Deliverables"
          , checkDetail =
              plural (length deliverables) "deliverable"
                <> " and "
                <> T.pack (show (length acceptance))
                <> " acceptance "
                <> (if length acceptance == 1 then "criterion" else "criteria")
                <> " of its own, read from "
                <> source
          , checkSeverity = Minor
          , checkUrl = Nothing
          , checkLine = Nothing
          , checkCode = Nothing
          , checkAtGuess = False
          , checkTests = Nothing
          }
      ]
  where
    criteria = specCriteria spec
    deliverables = [c | c <- criteria, isDeliverable c]
    acceptance = [c | c <- criteria, not (isDeliverable c)]
    source = case specSource spec of
      FromProposal -> "the proposal"
      FromIssue why -> "the issue body, because " <> why

-- | The check that says no list of criteria could be read.
unverifiedSpec :: Check
unverifiedSpec =
  Check
    { checkRule = "MS-SPEC"
    , checkStatus = Unverified
    , checkSubject = "Deliverables"
    , checkDetail = "no list found"
    , checkSeverity = Minor
    , checkUrl = Nothing
    , checkLine = Nothing
    , checkCode = Nothing
    , checkAtGuess = False
    , checkTests = Nothing
    }

-- | Whether a criterion is a deliverable: its id names one (D1, D2, ...).
isDeliverable :: Criterion -> Bool
isDeliverable criterion = case T.uncons (criterionId criterion) of
  Just (first, _) -> first == 'D' || first == 'd'
  Nothing -> False
