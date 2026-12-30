-- | Requirements collection: the phase that assembles what the pipeline
-- needs before the gates and checks run. Three private sub-steps gather
-- the data each downstream step consumes: 'collectForGates' reads the
-- issue, comments and spec; 'collectForChecks' derives the delivery data;
-- 'collectForEvidence' loads the checklist policy.
module Dfreview.Job.RequirementsCollection
  ( CollectedRequirements (..)
  , collectRequirements
  , GatesData (..)
  , ChecksData (..)
  , collectForChecks
  ) where

import Control.Concurrent.Async (concurrently)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.AsOf (asOfCutoff, bodyEditedAt, issueAsOf)
import Dfreview.Checks.Report (bareComments, bodyIsReport, earlierComments, laterComments, linksOfReport, orShortComments, othersBefore, ownWords, pickReport, unlinkedAuthors, unlinkedCommenters)
import Dfreview.Checks.Repos (capRepos, deliveredRepos, upstreamOwners)
import Dfreview.Config (fundRepo, rootFile)
import Dfreview.Config.Limits (ReadLimits, limitsReads)
import Dfreview.Evidence.Checklist (Checklist (..), loadChecklist)
import Dfreview.Fingerprint (reportHash)
import Dfreview.GitHub (Comment (..), GhError, GitHub, Issue (..), describeError, getComments, getIssue)
import Dfreview.Job.Env (Env (..))
import Dfreview.Spec (loadSpec)
import Dfreview.Types.Milestone
  ( IssueRef (..)
  , IssueState (..)
  , ReportComment (..)
  , Spec
  , reportTime
  )
import Dfreview.Types.Writes (StartArtifact (..))

-- | Everything assembled before the gates and checks run: the issue, its
-- comments, the delivery report, the repositories to check, the proposal
-- criteria, and the data the checks step needs to resolve commits.
data CollectedRequirements = CollectedRequirements
  { reqsIssue :: Issue
  -- ^ The full issue, as the gates read it.
  , reqsAllComments :: [Comment]
  -- ^ All comments before the cutoff, as the gates read them.
  , reqsGrantees :: [Text]
  -- ^ Lowercased grantee logins.
  , reqsNotes :: [Text]
  -- ^ Cutoff notes and "no delivery report" note.
  , reqsHash :: Text
  -- ^ Fingerprint of the report body, for unchanged detection.
  , reqsIssueRef :: IssueRef
  -- ^ The condensed issue reference for the context.
  , reqsSpec :: Spec
  -- ^ The loaded proposal criteria.
  , reqsReports :: [ReportComment]
  -- ^ The delivery report comments, or the short ones read in their place.
  , reqsGateReports :: [ReportComment]
  -- ^ The delivery report comments alone, for the gates.
  , reqsLaterComments :: [ReportComment]
  -- ^ Comments posted after the latest delivery report.
  , reqsEarlierComments :: [ReportComment]
  -- ^ The grantee's other comments, posted before the latest delivery report.
  , reqsOthers :: [ReportComment]
  -- ^ Comments posted before the delivery report by accounts other than a
  -- bot, a grantee, the champion or a listed reviewer, and those of the last
  -- two that the report links.
  , reqsUnlinked :: [Text]
  -- ^ With no delivery report of the grantee set, the accounts outside the
  -- grant that posted one, which a listed reviewer can link.
  , reqsUnlinkedCommenters :: [Text]
  -- ^ With nothing read as the delivery, the accounts not linked to the
  -- grant that posted a comment with a link or a picture.
  , reqsBareComments :: [Text]
  -- ^ With nothing read as the delivery, the addresses of the grantee's
  -- comments with neither a link nor a picture.
  , reqsRepos :: [Text]
  -- ^ Repositories whose delivered commits the checks step resolves.
  , reqsReposPastLimit :: [Text]
  -- ^ The other delivered repositories, which are past the limit and not read.
  , reqsReportAt :: UTCTime
  -- ^ The time the delivered work is held to.
  , reqsReportLinks :: [Text]
  -- ^ Links extracted from the delivery reports.
  , reqsReportText :: Text
  -- ^ The delivery reports in their own words, as one text.
  , reqsChecklist :: Checklist
  -- ^ The evidence checklist policy, loaded from @criteria/evidence-checklist.json@.
  }

-- | Assemble what the pipeline needs before the gates and checks run, by
-- delegating to three focused sub-steps.
collectRequirements :: Env -> StartArtifact -> IO CollectedRequirements
collectRequirements env@Env{envLimits} start@StartArtifact{startGrantees, startIssue} = do
  let grantees = map T.toLower startGrantees
  (checklist, gd@GatesData{gdIssue = issue, gdNotes, gdAllComments, gdSpec}) <-
    concurrently (collectForEvidence env) (collectForGates env grantees start)
  let ChecksData
        { cdReports
        , cdGateReports
        , cdLaterComments
        , cdEarlierComments
        , cdOthers
        , cdRepos
        , cdReposPastLimit
        , cdReportAt
        , cdReportLinks
        , cdReportText
        , cdUnlinked
        , cdUnlinkedCommenters
        , cdBareComments
        , cdNotes
        } = collectForChecks (limitsReads envLimits) grantees gd
      notes = gdNotes <> cdNotes
      hash = reportHash startIssue (issueBody issue) cdReports
  pure
    CollectedRequirements
      { reqsIssue = issue
      , reqsAllComments = gdAllComments
      , reqsGrantees = grantees
      , reqsNotes = notes
      , reqsHash = hash
      , reqsIssueRef = issueRefOf issue
      , reqsSpec = gdSpec
      , reqsReports = cdReports
      , reqsGateReports = cdGateReports
      , reqsLaterComments = cdLaterComments
      , reqsEarlierComments = cdEarlierComments
      , reqsOthers = cdOthers
      , reqsUnlinked = cdUnlinked
      , reqsUnlinkedCommenters = cdUnlinkedCommenters
      , reqsBareComments = cdBareComments
      , reqsRepos = cdRepos
      , reqsReposPastLimit = cdReposPastLimit
      , reqsReportAt = cdReportAt
      , reqsReportLinks = cdReportLinks
      , reqsReportText = cdReportText
      , reqsChecklist = checklist
      }

-- | The issue as the context reads it: its number, title, address, state
-- and body.
issueRefOf :: Issue -> IssueRef
issueRefOf Issue{issueNumber, issueTitle, issueUrl, issueOpen, issueBody} =
  IssueRef
    { issueRefNumber = issueNumber
    , issueRefTitle = issueTitle
    , issueRefUrl = issueUrl
    , issueRefState = if issueOpen then Open else Closed
    , issueRefBody = issueBody
    }

-- Collecting for the evidence step -----------------------------------------

-- | The evidence checklist policy, loaded from
-- @criteria/evidence-checklist.json@. A file that does not load stops the
-- job: the policy cannot be guessed.
collectForEvidence :: Env -> IO Checklist
collectForEvidence (Env{envRoot}) = do
  checklist <- loadChecklist $ rootFile envRoot "criteria/evidence-checklist.json"
  either (fail . T.unpack) pure checklist

-- Collecting for the gates step --------------------------------------------

-- | The issue, all pre-cutoff comments, and the loaded spec — what the
-- gates step reads directly.
data GatesData = GatesData
  { gdIssue :: Issue
  -- ^ The grant milestone issue — the central object of the entire review.
  , gdBodyEditedAt :: Maybe UTCTime
  -- ^ When the issue's body was last edited, by the cutoff if there is one.
  -- Read only when the body is the delivery report.
  , gdAllComments :: [Comment]
  -- ^ All comments before the cutoff, unfiltered.
  , gdFilteredComments :: [Comment]
  -- ^ Comments after any as-of cutoff is applied; used to find the report.
  , gdReviewers :: [Text]
  -- ^ The champion and the listed reviewers, by login in lower case: their
  -- comments confirm no adoption unless the report links them, are never
  -- taken for the delivery of an account outside the grant, and are the
  -- team's only when the report is theirs.
  , gdSpec :: Spec
  -- ^ The acceptance criteria the grant was approved against.
  , gdNotes :: [Text]
  -- ^ Notes from the as-of cutoff on the issue and comments.
  }

-- | Fetch everything the gates need to reach a decision: the current issue,
-- its comment history, and the accepted proposal.
collectForGates :: Env -> [Text] -> StartArtifact -> IO GatesData
collectForGates (Env{envGitHub}) grantees (StartArtifact{startIssue, startAsOf, startChampions, startReviewers}) = do
  let issueChain = do
        issueNow <- readIssueOr envGitHub startIssue
        (issue, issueNotes) <- issueAsOf envGitHub startAsOf issueNow
        bodyEdited <- if bodyIsReport (`elem` grantees) issue then bodyEditedAt envGitHub startAsOf issueNow else pure Nothing
        spec <- loadSpec envGitHub startAsOf issue
        pure (issue, issueNotes, bodyEdited, spec)
      commentChain = do
        allComments <- readCommentsOr envGitHub startIssue
        (comments, commentNotes) <- asOfCutoff envGitHub startAsOf allComments
        pure (allComments, comments, commentNotes)
  ((issue, issueNotes, bodyEdited, spec), (allComments, comments, commentNotes)) <-
    concurrently issueChain commentChain
  pure
    GatesData
      { gdIssue = issue
      , gdBodyEditedAt = bodyEdited
      , gdAllComments = allComments
      , gdFilteredComments = comments
      , gdReviewers = map T.toLower (startChampions <> startReviewers)
      , gdSpec = spec
      , gdNotes = issueNotes <> commentNotes
      }

orFail :: Either GhError a -> IO a
orFail = either (fail . T.unpack . describeError) pure

-- | The issue as GitHub has it; the job cannot go on without it.
readIssueOr :: GitHub -> Int -> IO Issue
readIssueOr github issueNo = orFail =<< getIssue github fundRepo issueNo

-- | The comments of the issue, oldest first; the job cannot go on without
-- them.
readCommentsOr :: GitHub -> Int -> IO [Comment]
readCommentsOr github issueNo = orFail =<< getComments github fundRepo issueNo

-- Collecting for the checks step -------------------------------------------

-- | The delivery data the checks step needs: which reports were found,
-- which repositories to resolve, and their links and timing.
data ChecksData = ChecksData
  { cdReports :: [ReportComment]
  -- ^ What the grantee claims to have delivered — the starting point for all checks.
  , cdGateReports :: [ReportComment]
  -- ^ The delivery report alone, for the gates: a later comment is no change of the report.
  , cdLaterComments :: [ReportComment]
  -- ^ Follow-ups the grantee posted after the report, in case the delivery was later revised.
  , cdEarlierComments :: [ReportComment]
  -- ^ What else the grantee posted before the report, where it may have given what an item asks for.
  , cdOthers :: [ReportComment]
  -- ^ What other accounts posted before the report, where an adopter may have confirmed.
  , cdRepos :: [Text]
  -- ^ Where to look for the delivered code.
  , cdReposPastLimit :: [Text]
  -- ^ The other delivered repositories, which are past the limit and not read.
  , cdReportAt :: UTCTime
  -- ^ The deadline for evidence: commits after this time do not count as delivered.
  , cdReportLinks :: [Text]
  -- ^ The evidence links the grantee provided in the report.
  , cdReportText :: Text
  -- ^ The grantee's delivery statement in its own words, joined in one place for steps that need to read it whole.
  , cdUnlinked :: [Text]
  -- ^ With no delivery report of the grantee set, the accounts outside the
  -- grant that posted one.
  , cdUnlinkedCommenters :: [Text]
  -- ^ With nothing read as the delivery, the accounts not linked to the
  -- grant that posted a comment with a link or a picture.
  , cdBareComments :: [Text]
  -- ^ With nothing read as the delivery, the addresses of the grantee's
  -- comments with neither a link nor a picture.
  , cdNotes :: [Text]
  -- ^ A warning surfaced to reviewers when the grantee has not submitted a report.
  }

-- | Derive delivery data from the gates data. Pure: everything is already
-- in hand from the GitHub reads.
collectForChecks :: ReadLimits -> [Text] -> GatesData -> ChecksData
collectForChecks limits grantees gd@GatesData{gdBodyEditedAt, gdFilteredComments, gdReviewers} =
  let isGrantee = (`elem` grantees)
      picked = pickReport isGrantee gdBodyEditedAt (gdIssue gd) gdFilteredComments
      unlinked = unlinkedAuthors gdReviewers picked (gdIssue gd) gdFilteredComments
      reports = if null unlinked then orShortComments isGrantee gdFilteredComments picked else picked
      reportLinks = concatMap linksOfReport reports
      reportText = ownWords reports
      reportAt = reportTimeOf reports (gdIssue gd)
      (repos, pastLimit) =
        capRepos
          limits
          (deliveredRepos upstreamOwners (gdSpec gd) (issueRefOf (gdIssue gd)) reportLinks grantees)
   in ChecksData
        { cdReports = reports
        , cdGateReports = picked
        , cdLaterComments = laterComments reports gdFilteredComments
        , cdEarlierComments = earlierComments isGrantee gdReviewers reports gdFilteredComments
        , cdOthers = othersBefore isGrantee gdReviewers reports gdFilteredComments
        , cdRepos = repos
        , cdReposPastLimit = pastLimit
        , cdReportAt = reportAt
        , cdReportLinks = reportLinks
        , cdReportText = reportText
        , cdUnlinked = unlinked
        , cdUnlinkedCommenters = unlinkedCommenters isGrantee reports gdFilteredComments
        , cdBareComments = bareComments isGrantee reports gdFilteredComments
        , cdNotes = noReportNote picked
        }

-- | The time the delivered work is held to: when the report was posted or
-- last changed. With no report, the issue's last change.
reportTimeOf :: [ReportComment] -> Issue -> UTCTime
reportTimeOf [] Issue{issueUpdatedAt} = issueUpdatedAt
reportTimeOf reports _ = maximum (map reportTime reports)

-- | The note that says the issue holds no delivery report.
noReportNote :: [ReportComment] -> [Text]
noReportNote [] = ["The issue holds no delivery report."]
noReportNote _ = []
