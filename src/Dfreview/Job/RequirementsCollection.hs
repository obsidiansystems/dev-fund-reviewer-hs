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
import Dfreview.AsOf (asOfCutoff, issueAsOf)
import Dfreview.Champion (isChampion)
import Dfreview.Checks.Report (laterComments, pickReport, unlinkedAuthors)
import Dfreview.Checks.Repos (capRepos, deliveredRepos, upstreamOwners)
import Dfreview.Config (fundRepo, rootFile)
import Dfreview.Config.Limits (ReadLimits, limitsReads)
import Dfreview.Evidence.Checklist (Checklist (..), loadChecklist)
import Dfreview.Fingerprint (reportHash)
import Dfreview.GitHub (Comment (..), GhError, GitHub, Issue (..), describeError, getComments, getIssue)
import Dfreview.Job.Env (Env (..))
import Dfreview.Markdown (linkUrl, links, ownText)
import Dfreview.Spec (loadSpec)
import Dfreview.Types.Milestone
  ( IssueRef (..)
  , IssueState (..)
  , Proposal (..)
  , ReportComment (..)
  , Spec (..)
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
  -- ^ The delivery report comments.
  , reqsLaterComments :: [ReportComment]
  -- ^ Comments posted after the latest delivery report.
  , reqsUnlinked :: [Text]
  -- ^ With no delivery report of the grantee set, the accounts outside the
  -- grant that posted one, which a listed reviewer can link.
  , reqsRepos :: [Text]
  -- ^ Repositories whose delivered commits the checks step resolves.
  , reqsReportAt :: UTCTime
  -- ^ The time the delivered work is held to.
  , reqsReportLinks :: [Text]
  -- ^ Links extracted from the delivery reports.
  , reqsReportText :: Text
  -- ^ The concatenated body of the delivery reports.
  , reqsChecklist :: Checklist
  -- ^ The evidence checklist policy, loaded from @criteria/evidence-checklist.json@.
  }

-- | Assemble what the pipeline needs before the gates and checks run, by
-- delegating to three focused sub-steps.
collectRequirements :: Env -> StartArtifact -> IO CollectedRequirements
collectRequirements env@Env{envLimits} start@StartArtifact{startGrantees, startReviewers, startChampions, startIssue} = do
  (checklist, gd@GatesData{gdIssue = issue, gdNotes, gdAllComments, gdFilteredComments, gdSpec}) <-
    concurrently (collectForEvidence env) (collectForGates env start)
  let grantees = map T.toLower startGrantees
      -- a listed reviewer's /verify links no grantee, listed reviewer or champion
      linkable login = login `notElem` (grantees <> map T.toLower startReviewers) && not (isChampion startChampions login)
      ChecksData
        { cdReports
        , cdLaterComments
        , cdRepos
        , cdReportAt
        , cdReportLinks
        , cdReportText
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
      , reqsLaterComments = cdLaterComments
      , reqsUnlinked = unlinkedAuthors linkable cdReports issue gdFilteredComments
      , reqsRepos = cdRepos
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
  , gdAllComments :: [Comment]
  -- ^ All comments before the cutoff, unfiltered.
  , gdFilteredComments :: [Comment]
  -- ^ Comments after any as-of cutoff is applied; used to find the report.
  , gdSpec :: Spec
  -- ^ The acceptance criteria the grant was approved against.
  , gdNotes :: [Text]
  -- ^ Notes from the as-of cutoff on the issue and comments.
  }

-- | Fetch everything the gates need to reach a decision: the current issue,
-- its comment history, and the accepted proposal.
collectForGates :: Env -> StartArtifact -> IO GatesData
collectForGates (Env{envGitHub}) (StartArtifact{startIssue, startAsOf}) = do
  let issueChain = do
        issueNow <- readIssueOr envGitHub startIssue
        (issue, issueNotes) <- issueAsOf envGitHub startAsOf issueNow
        spec <- loadSpec envGitHub startAsOf issue
        pure (issue, issueNotes, spec)
      commentChain = do
        allComments <- readCommentsOr envGitHub startIssue
        (comments, commentNotes) <- asOfCutoff envGitHub startAsOf allComments
        pure (allComments, comments, commentNotes)
  ((issue, issueNotes, spec), (allComments, comments, commentNotes)) <-
    concurrently issueChain commentChain
  pure
    GatesData
      { gdIssue = issue
      , gdAllComments = allComments
      , gdFilteredComments = comments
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
  , cdLaterComments :: [ReportComment]
  -- ^ Follow-ups the grantee posted after the report, in case the delivery was later revised.
  , cdRepos :: [Text]
  -- ^ Where to look for the delivered code.
  , cdReportAt :: UTCTime
  -- ^ The deadline for evidence: commits after this time do not count as delivered.
  , cdReportLinks :: [Text]
  -- ^ The evidence links the grantee provided in the report.
  , cdReportText :: Text
  -- ^ The grantee's delivery statement, joined in one place for steps that need to read it whole.
  , cdNotes :: [Text]
  -- ^ A warning surfaced to reviewers when the grantee has not submitted a report.
  }

-- | Derive delivery data from the gates data. Pure: everything is already
-- in hand from the GitHub reads.
collectForChecks :: ReadLimits -> [Text] -> GatesData -> ChecksData
collectForChecks limits grantees gd@GatesData{gdFilteredComments} =
  let isGrantee = (`elem` grantees)
      reports = pickReport isGrantee (gdIssue gd) gdFilteredComments
      reportLinks = concatMap linksOfReport reports
      reportText = T.intercalate "\n\n" (map reportBody reports)
      reportAt = reportTimeOf reports (gdIssue gd)
      repos =
        capRepos
          limits
          (deliveredRepos upstreamOwners (proposalTextOf (gdSpec gd)) (issueBody (gdIssue gd)) reportLinks grantees)
   in ChecksData
        { cdReports = reports
        , cdLaterComments = laterComments reports gdFilteredComments
        , cdRepos = repos
        , cdReportAt = reportAt
        , cdReportLinks = reportLinks
        , cdReportText = reportText
        , cdNotes = noReportNote reports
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

-- | The links of one report comment, in the order its text holds them.
-- Links inside text the comment quotes from someone else are left out.
linksOfReport :: ReportComment -> [Text]
linksOfReport = map linkUrl . links . ownText . reportBody

-- | The proposal text the criteria were read from, if a proposal was read.
proposalTextOf :: Spec -> Text
proposalTextOf = maybe "" proposalText . specProposal
