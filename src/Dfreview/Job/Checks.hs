{-# LANGUAGE ViewPatterns #-}

-- | The checks step: resolve the delivered commits, unpack the delivered
-- code, and run every code check. It receives a @ChecksInput@ assembled
-- by the orchestrator and returns the assembled context, all check
-- results, the repositories whose code could not be read, and the notes
-- produced here.
module Dfreview.Job.Checks
  ( ChecksInput (..)
  , ChecksOutput (..)
  , collectChecks
  , deliveryCheck
  , specChecks
  , atGuess
  , guessNotes
  , resolvedTargets
  , pastLimitChecks
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (forM)
import Data.Containers.ListUtils (nubOrdOn)
import Data.List (partition)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Checks.Attestations (attestationChecks)
import Dfreview.Checks.Delivered (deliveredTarget)
import Dfreview.Checks.Files (fileChecks)
import Dfreview.Checks.Hidden (hiddenChecks)
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.Links (linkChecks)
import Dfreview.Checks.Names (nameChecks)
import Dfreview.Checks.OnChain (onChainChecks)
import Dfreview.Checks.Report (unlinkedWords)
import Dfreview.Checks.Unfinished (unfinishedChecks)
import Dfreview.Checks.Url (LinkKind (..), classifyLink, sameRepo)
import Dfreview.Checks.Usage (usageChecks)
import Dfreview.Checks.Versions (versionChecks)
import Dfreview.Config (Root)
import Dfreview.Config.Limits (ReadLimits (..))
import Dfreview.Config.Rules (Rules, check, loadRules)
import Dfreview.GitHub (GitHub)
import Dfreview.Http (Http)
import Dfreview.Text (day, failureLine, mentioned, plural, sentenceList)
import Dfreview.Types.Artifacts (UnreadRepo)
import Dfreview.Types.Check (Check (..), Severity (..), Status (..))
import Dfreview.Types.Milestone
  ( Context (..)
  , Criterion (..)
  , IssueRef
  , Proposal (..)
  , ReportComment (..)
  , Spec (..)
  , SpecSource (..)
  , Target (..)
  , reportAuthors
  , reportTime
  )
import Dfreview.Verify.Claims.Common (proposalUrl)
import Dfreview.Verify.Sources (configuredScan)
import Dfreview.Workspace (openWorkspace, workspaceProblems)
import System.FilePath ((</>))

-- | What the orchestrator gives the checks step: the clients, the data
-- gathered by requirements collection, and the workspace root.
data ChecksInput = ChecksInput
  { ciRoot :: Root
  , ciLimits :: ReadLimits
  , ciGitHub :: GitHub
  , ciHttp :: Http
  , ciDir :: FilePath
  , ciGrantees :: [Text]
  , ciIssueRef :: IssueRef
  , ciSpec :: Spec
  , ciReports :: [ReportComment]
  , ciUnlinked :: [Text]
  , ciLaterComments :: [ReportComment]
  , ciEarlierComments :: [ReportComment]
  , ciOthers :: [ReportComment]
  , ciRepos :: [Text]
  , ciReposPastLimit :: [Text]
  -- ^ The other delivered repositories, past the limit, which no check reads.
  , ciReportAt :: UTCTime
  , ciReportLinks :: [Text]
  , ciReportText :: Text
  , ciAsOf :: Maybe UTCTime
  -- ^ The cutoff, for a measurement of a past milestone.
  }

-- | What the checks step returns: the assembled context (with resolved
-- targets), all check results with 'atGuess' applied, the delivered
-- repositories whose code could not be read, each with why, and the notes
-- produced here.
data ChecksOutput = ChecksOutput
  { coContext :: Context
  , coChecks :: [Check]
  , coUnread :: [UnreadRepo]
  , coNotes :: [Text]
  }

-- | Resolve the delivered commits, open the workspace, and run every
-- check. The context returned here — with the resolved targets — is what
-- the orchestrator writes into the artifact.
collectChecks :: ChecksInput -> IO ChecksOutput
collectChecks input = do
  rules <- loadRules (ciRoot input)
  (delivered, msRefChecks) <- unzip <$> forM (ciRepos input) (deliveredOf rules input)
  let (targets, unresolved) = resolvedTargets delivered (ciReposPastLimit input)
  workspace <- openWorkspace (ciHttp input) (ciDir input </> "workspace") targets
  let context =
        Context
          { contextIssue = ciIssueRef input
          , contextSpec = ciSpec input
          , contextDelivery = ciReports input
          , contextLater = ciLaterComments input
          , contextEarlier = ciEarlierComments input
          , contextOthers = ciOthers input
          , contextTargets = targets
          }
      checkInput =
        CheckInput
          { inputRules = rules
          , inputLimits = ciLimits input
          , inputGitHub = ciGitHub input
          , inputHttp = ciHttp input
          , inputContext = context
          , inputWorkspace = workspace
          , inputGrantees = ciGrantees input
          , inputUnresolved = unresolved
          , inputAsOf = ciAsOf input
          }
  ioChecks <- readChecks checkInput
  let allChecks =
        catMaybes msRefChecks
          <> pastLimitChecks rules (ciLimits input) (ciReposPastLimit input)
          <> deliveryCheck (ciUnlinked input) (ciReports input)
          <> specChecks (ciSpec input)
          <> hiddenChecks checkInput
          <> unfinishedChecks checkInput
          <> usageChecks checkInput
          <> ioChecks
  pure
    ChecksOutput
      { coContext = context
      , coChecks = map (atGuess targets) allChecks
      , coUnread = workspaceProblems workspace
      , coNotes = guessNotes targets
      }

-- | The delivered repositories whose delivered commit is known, which the
-- checks read, and the names of the others ('inputUnresolved'): those of a
-- citation that could not be looked up, those with no commit before the
-- report that could be read, and the given ones past the limit.
resolvedTargets :: [Target] -> [Text] -> ([Target], [Text])
resolvedTargets delivered pastLimit = (targets, map targetRepo unresolved <> pastLimit)
  where
    (unresolved, targets) = partition (T.null . targetSha) delivered

-- | MS-REF of the delivered repositories past the limit of a review: that it
-- did not read them, and how many it reads.
pastLimitChecks :: Rules -> ReadLimits -> [Text] -> [Check]
pastLimitChecks rules limits pastLimit =
  [ check rules "MS-REF" Unverified "Repositories not read" $
      "The review reads at most "
        <> T.pack (show (readReposPerReport limits))
        <> " of the delivered repositories, so it did not read "
        <> mentioned pastLimit
        <> "."
  | not (null pastLimit)
  ]

-- | A delivered repository with the commit the review takes as delivered,
-- and its MS-REF check. A repository whose commit could not be resolved
-- has an empty sha: its check or those of its links say why, and no later
-- check reads it.
deliveredOf :: Rules -> ChecksInput -> Text -> IO (Target, Maybe Check)
deliveredOf rules input repo =
  deliveredTarget rules (ciGitHub input) (ciReportAt input) repo (ciReportLinks input) (ciReportText input) (ciReports input)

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
      , run "MS-NAMES" "Settings the README and the report name" (nameChecks input)
      , run "MS-ONCHAIN" "Update IDs" (onChainChecks input =<< configuredScan)
      , run "AT-ATTEST" "Attestations and test logs" (attestationChecks input)
      ]
  where
    run rule subject checks = do
      outcome <- try checks
      pure $ case outcome of
        Right found -> found
        Left (problem :: SomeException) ->
          [ check (inputRules input) rule Unverified subject $
              "These checks could not be run: " <> failureLine problem
          ]

-- | MS-DELIVERY: the delivery report is posted on the milestone issue, or
-- comments that the review reads in its place. Only those of the grantee set
-- count. Without either, the check names, as code, the accounts not linked
-- to the grant that posted a report, in the words of the review's header.
-- What was read gives the day of its first comment, and those of its last
-- comment and of its last edit when they are later.
deliveryCheck :: [Text] -> [ReportComment] -> [Check]
deliveryCheck unlinked [] =
  [ Check
      { checkRule = "MS-DELIVERY"
      , checkStatus = Unverified
      , checkSubject = "Delivery report"
      , checkDetail = noneFound
      , checkSeverity = Major
      , checkUrl = Nothing
      , checkLine = Nothing
      , checkCode = Nothing
      , checkAtGuess = False
      , checkTests = Nothing
      , checkPackage = Nothing
      }
  ]
  where
    noneFound
      | null unlinked = "none found"
      | otherwise = "none found from an account linked to the grant; report by " <> unlinkedWords unlinked
deliveryCheck _ reports@(first : _) =
  [ Check
      { checkRule = "MS-DELIVERY"
      , checkStatus = Pass
      , checkSubject = "Delivery report"
      , checkDetail =
          plural (length reports) "delivery comment"
            <> " by "
            <> sentenceList (reportAuthors reports)
            <> ", "
            <> sentenceList (map (uncurry (<>)) days)
      , checkSeverity = Major
      , checkUrl = Just (reportUrl first)
      , checkLine = Nothing
      , checkCode = Nothing
      , checkAtGuess = False
      , checkTests = Nothing
      , checkPackage = Nothing
      }
  ]
  where
    -- a day that several of these share is given as the first of them
    days =
      nubOrdOn
        snd
        [ ("first on ", day (reportCreatedAt first))
        , ("last on ", day (maximum (map reportCreatedAt reports)))
        , ("last edited on ", day (maximum (map reportTime reports)))
        ]

-- | MS-SPEC: the milestone's deliverables and acceptance criteria can be
-- read, with how many of each and where they were read from. The check links
-- the milestone's section of the proposal.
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
                <> T.pack (show nAcceptance)
                <> " acceptance "
                <> (if nAcceptance == 1 then "criterion" else "criteria")
                <> ", read from "
                <> source
          , checkSeverity = Minor
          , checkUrl = page
          , checkLine = Nothing
          , checkCode = Nothing
          , checkAtGuess = False
          , checkTests = Nothing
          , checkPackage = Nothing
          }
      ]
  where
    criteria = specCriteria spec
    (deliverables, acceptance) = partition isDeliverable criteria
    nAcceptance = length acceptance
    (source, page) = case specSource spec of
      FromProposal -> ("the proposal", sectionUrl <$> specProposal spec)
      FromIssue why -> ("the issue body, because " <> why, Nothing)
    sectionUrl proposal = proposalUrl proposal (proposalSection proposal)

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
    , checkPackage = Nothing
    }

-- | Whether a criterion is a deliverable: its id names one (D1, D2, ...).
isDeliverable :: Criterion -> Bool
isDeliverable (criterionId -> T.uncons -> Just (c, _)) = c == 'D' || c == 'd'
isDeliverable _ = False

-- | A check that failed at a commit the bot guessed says nothing sure of
-- the delivery: it is marked and turned unverified. A check of a guessed
-- repository's tree has the repository as its subject up to a blank or a
-- colon, as MS-CI's "acme/sdk CI at 0123456789ab" does, and a link check
-- of a file or a folder in it has a link into it as its subject, as the
-- check of a linked CI run has the run's address. The checks of a posted
-- test log are marked when one target is a guess, as the log may be of that
-- repository; the other checks of the delivered trees that name no
-- repository are marked when every target is. A check of another
-- repository, or of a pull request, a release or a package, was not made at
-- the guessed commit, so its failure stands.
-- MS-REF fails on what the report cites, not on the guessed commit, so
-- its failure stands.
atGuess :: [Target] -> Check -> Check
atGuess targets c
  | checkStatus c /= Fail = c
  | checkAtGuess c = unverified c
  | madeInGuessedRepo = unverified c{checkAtGuess = True}
  | readsTree && everyTargetGuessed = unverified c{checkAtGuess = True}
  | otherwise = c
  where
    readsTree = checkRule c `elem` treeRules
    guessed = [targetRepo t | t <- targets, targetGuessed t]
    isGuessed repo = any (sameRepo repo) guessed
    madeInGuessedRepo = case (checkRule c, classifyLink (checkSubject c)) of
      ("MS-EVIDENCE", LinkBlob repo _ _) -> isGuessed repo
      ("MS-EVIDENCE", LinkTree repo _ _) -> isGuessed repo
      ("AT-TRACE", LinkActionRun repo _) -> isGuessed repo
      ("AT-TRACE", _) -> not (null guessed)
      _ -> readsTree && isGuessed (T.takeWhile (\char -> char /= ' ' && char /= ':') (checkSubject c))
    everyTargetGuessed = not (null targets) && all targetGuessed targets
    unverified found = found{checkStatus = Unverified}

-- | The rules whose check reads the delivered tree at the target commit,
-- or holds a posted log to it, and so is a guess whenever every target is.
treeRules :: [Text]
treeRules = ["MS-FILES", "MS-LICENSE", "MS-CI", "MS-NAMES", "AT-TRACE"]

-- | Why the review names repositories whose delivered version is not fixed.
guessNotes :: [Target] -> [Text]
guessNotes targets = case [targetRepo t | t <- targets, targetGuessed t] of
  [] -> []
  repos ->
    [ "The delivered version of "
        <> sentenceList repos
        <> " is not fixed by the delivery report, so the checks read a commit the bot took as delivered:"
        <> " the head at the report of the branch that it links, or else of the default branch, or the last commit dated before it"
        <> " where GitHub's record of pushes does not reach back or could not be read."
    ]
