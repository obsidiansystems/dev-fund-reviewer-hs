-- | The facts of one issue that a trigger decision needs, and the reads
-- that build them.
--
-- Every decision in "Dfreview.Trigger" is pure and takes a 'Who'. Both the
-- routing and the start call 'readFacts' to build the same one: the issue,
-- its comments, the bot's state in its own comment, the Fund's lists, the
-- milestone's spec, the grantee set and the champions.
module Dfreview.Trigger.Facts
  ( -- * The facts of an issue
    Who (..)
  , whoStartable
  , chargedToday

    -- * Building them
  , FactOptions (..)
  , Facts (..)
  , readFacts
  , readFactsWithLists
  , proposalAreas
  , botLoginFor
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime (..))
import Dfreview.AsOf (issueAsOf)
import Dfreview.Champion (findChampions, isChampion)
import Dfreview.Checks.Report (looksLikeReport, pickReport)
import Dfreview.Config (Root, fundRepo)
import Dfreview.Fingerprint (reportHash)
import Dfreview.GitHub (Comment (..), GitHub, Issue (..), Pull (..), describeError, getComments, getIssue, getPull)
import Dfreview.Grantees (resolveGrantees)
import Dfreview.Kind (isAmendment, isMilestoneIssue)
import Dfreview.People (capacity, isTeamStaff, loadFundLists)
import Dfreview.People.Org (splitOrgs)
import Dfreview.Spec (loadSpec)
import Dfreview.State (findBotComment, readState)
import Dfreview.Types.Milestone (Proposal (..), ReportComment (..), Spec (..))
import Dfreview.Types.People (Capacity (..), FundLists (..), Grant (..), People (..), Tagging (..))
import Dfreview.Types.Run (Mode (..))
import Dfreview.Types.State (BotState (..), RunEntry (..), emptyState)

-- Who ---------------------------------------------------------------------

-- | The facts of one issue that a decision needs. The route reads them all
-- from GitHub and the Fund's lists, so that every decision stays pure.
data Who = Who
  { whoIssue :: Int
  , whoMilestone :: Bool
  -- ^ The issue is a milestone issue: not a pull request, not an amendment.
  , whoExcluded :: Bool
  -- ^ The issue is one nobody may start the bot on: a pull request or an
  -- amendment. A milestone issue is never excluded.
  , whoOpen :: Bool
  , whoCapacity :: Text -> Capacity
  -- ^ What each login is on this issue: 'AsGrantee' when it is in the
  -- grantee set, the state's linked logins included and listed reviewers of
  -- the grant's organization included (the conflict rule); 'AsReviewer'
  -- when it is a listed reviewer or the milestone's champion; 'AsOther'
  -- otherwise. The logins it takes are in lower case.
  , whoTeamStaff :: Text -> Bool
  , whoReported :: Bool
  -- ^ The grantee set has a delivery report on the issue, as the review
  -- picks reports.
  , whoPostedReport :: Text -> Bool
  -- ^ This login posted a delivery-report-like comment on the issue, read
  -- by the report's own rules. A reviewer links only logins that did.
  , whoCouldBeReport :: Text -> Bool
  -- ^ This text could be a delivery report by anyone at all, read by its
  -- own words alone. A comment that fails it is never the report.
  , whoReportHash :: Text
  -- ^ The report hash of the issue as it stands now, computed by the route
  -- with 'Dfreview.Fingerprint.reportHash'. The daily pass compares it with
  -- the one the posted review read.
  , whoState :: BotState
  , whoNow :: UTCTime
  , whoRunsPerDay :: Int
  -- ^ Charged runs per milestone issue per UTC day: three, from
  -- @config/limits.json@.
  , whoBotLogin :: Text
  , whoStartLabel :: Text
  -- ^ The repository's start label (@DFREVIEW_LABEL@). Empty: labels start
  -- nothing.
  }

-- | Whether someone of this role may start the bot on this issue at all: a
-- reviewer on any issue that is not excluded, anyone else on a milestone
-- issue. Whether it must also be open is a rule of the role, and every
-- check applies it itself, so that a closed issue gets its own refusal.
whoStartable :: Who -> Capacity -> Bool
whoStartable who role = case role of
  AsReviewer -> not (whoExcluded who)
  _ -> whoMilestone who

-- | The issue's charged runs of the UTC day of 'whoNow', that were not
-- refunded: a refunded run counts no more, so a run that failed for the
-- bot's own reasons or found no report is free.
chargedToday :: Who -> Int
chargedToday who = length [() | entry <- stateRuns (whoState who), counts entry]
  where
    counts entry =
      entryCharged entry
        && not (entryRefunded entry)
        && utctDay (entryAt entry) == utctDay (whoNow who)

-- The reads ----------------------------------------------------------------

-- | What a facts read is about: one issue, the bot, the repository's start
-- label, the clock, the mode and the run limit.
data FactOptions = FactOptions
  { factIssue :: Int
  , factBotLogin :: Text
  , factStartLabel :: Text
  , factNow :: UTCTime
  , factAsOf :: Maybe UTCTime
  -- ^ For a measurement of a past milestone: the proposal is read as it was
  -- then, and the review sees the issue only up to this time.
  , factMode :: Mode
  , factRunsPerDay :: Int
  }

-- | Everything the decision and the start need of one issue.
data Facts = Facts
  { factsWho :: Who
  , factsIssue :: Issue
  , factsComments :: [Comment]
  , factsBotComment :: Maybe Comment
  -- ^ The bot's own comment, whose second line holds the state.
  , factsLists :: FundLists
  , factsSpec :: Spec
  , factsGrantees :: [Text]
  , factsChampions :: [Text]
  , factsReviewers :: [Text]
  -- ^ The listed reviewers' logins, in lower case.
  }

-- | Read the Fund's lists and then the issue.
readFacts :: Root -> GitHub -> FactOptions -> IO Facts
readFacts root gh options = do
  lists <- loadLists root gh
  readFactsWithLists gh options lists

-- | Read one issue's facts, with the Fund's lists already read.
readFactsWithLists :: GitHub -> FactOptions -> FundLists -> IO Facts
readFactsWithLists gh options lists = do
  issue <- readIssue gh (factIssue options)
  comments <- readComments gh (factIssue options)
  let bot = findBotComment (factBotLogin options) comments
      state = stateOf options bot
  -- under a cutoff the milestone is found by the title the issue had then
  (issueThen, _) <- issueAsOf gh (factAsOf options) issue
  spec <- loadSpec gh (factAsOf options) issueThen
  grantees <- resolveGrantees gh lists state spec issue comments
  champions <- findChampions gh (listsPeople lists) grantees spec
  let who = whoOf options issue comments state lists spec grantees champions
  pure
    Facts
      { factsWho = who
      , factsIssue = issue
      , factsComments = comments
      , factsBotComment = bot
      , factsLists = lists
      , factsSpec = spec
      , factsGrantees = grantees
      , factsChampions = champions
      , factsReviewers = Map.keys (peopleByLogin (listsPeople lists))
      }

-- | The state the bot comment holds. A measurement reads no state, and an
-- issue without a bot comment has none. One that cannot be read is empty
-- here: the start rebuilds its run count ('Dfreview.Job.Start'), and the
-- routing, which cannot read the run history, may dispatch a run that its
-- start then refuses.
stateOf :: FactOptions -> Maybe Comment -> BotState
stateOf options bot = case factMode options of
  Measure -> emptyState (factIssue options)
  Review -> case bot of
    Just comment -> fromMaybe (emptyState (factIssue options)) (readState (factIssue options) (commentBody comment))
    Nothing -> emptyState (factIssue options)

-- | The facts of one issue, from reads already made.
whoOf :: FactOptions -> Issue -> [Comment] -> BotState -> FundLists -> Spec -> [Text] -> [Text] -> Who
whoOf options issue comments state lists spec grantees champions =
  Who
    { whoIssue = issueNumber issue
    , whoMilestone = isMilestoneIssue issue
    , whoExcluded = issueIsPull issue || isAmendment issue
    , whoOpen = issueOpen issue
    , whoCapacity = capacityOn people grantees orgs champions
    , whoTeamStaff = isTeamStaff people
    , whoReported = not (null reports)
    , whoPostedReport = \login -> T.toLower login `elem` map reportAuthor reports
    , whoCouldBeReport = looksLikeReport
    , whoReportHash = reportHash (issueNumber issue) (issueBody issue) reports
    , whoState = state
    , whoNow = factNow options
    , whoRunsPerDay = factRunsPerDay options
    , whoBotLogin = factBotLogin options
    , whoStartLabel = factStartLabel options
    }
  where
    people = listsPeople lists
    orgs = grantOrganizations spec lists
    -- who posted the report and its hash need no time, so the body's last edit is not read
    reports = pickReport (\login -> capacityOn people grantees orgs champions login == AsGrantee) Nothing issue comments

-- | What a login is on the issue, with a champion who is not a listed
-- reviewer standing as one.
capacityOn :: People -> [Text] -> [Text] -> [Text] -> Text -> Capacity
capacityOn people grantees orgs champions login = case capacity people grantees orgs login of
  AsOther
    | isChampion champions login -> AsReviewer
  role -> role

-- | The grant's organizations, for the conflict rule: the proposal's
-- @Organization@ field, split into the names it gives, and the entry of the
-- grant in @grantees.yml@.
grantOrganizations :: Spec -> FundLists -> [Text]
grantOrganizations spec lists = specOrgs <> grantFileOrgs
  where
    specOrgs = maybe [] splitOrgs (specOrganization spec)
    grantFileOrgs = case specProposal spec of
      Nothing -> []
      Just proposal -> concat [grantOrgs grant | grant <- listsGrants lists, grantPr grant == proposalPr proposal]

-- | The bot's login, the App's slug plus @[bot]@, never from a comment.
botLoginFor :: Text -> Text
botLoginFor slug = T.strip (T.replace "[bot]" "" slug) <> "[bot]"

readIssue :: GitHub -> Int -> IO Issue
readIssue gh n = do
  answer <- getIssue gh fundRepo n
  either (fail . T.unpack . describeError) pure answer

readComments :: GitHub -> Int -> IO [Comment]
readComments gh n = do
  answer <- getComments gh fundRepo n
  either (fail . T.unpack . describeError) pure answer

loadLists :: Root -> GitHub -> IO FundLists
loadLists root gh = do
  lists <- loadFundLists root gh
  either (fail . T.unpack) pure lists

-- | The labels of the proposal PR that are keys of the tagging list.
proposalAreas :: GitHub -> Spec -> Tagging -> IO [Text]
proposalAreas gh spec tagging = case specProposal spec of
  Nothing -> pure []
  Just proposal -> do
    answer <- getPull gh fundRepo (proposalPr proposal)
    case answer of
      Left why -> fail ("the proposal PR could not be read: " <> T.unpack (describeError why))
      Right pull ->
        pure [label | label <- pullLabels pull, isArea label]
  where
    isArea label = any ((== T.toLower label) . T.toLower) (Map.keys (taggingAreas tagging))
