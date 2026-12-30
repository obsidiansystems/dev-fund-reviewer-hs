-- | What a milestone promised, what was delivered, and where both were read.
module Dfreview.Types.Milestone
  ( -- * The promise
    CriterionKind (..)
  , Criterion (..)
  , Proposal (..)
  , SpecSource (..)
  , Spec (..)
  , criteriaProposal

    -- * The delivery
  , ReportComment (..)
  , reportTime
  , reportAuthors
  , Target (..)
  , NamedCommit (..)

    -- * The issue
  , IssueState (..)
  , IssueRef (..)

    -- * Everything the code checks read
  , Context (..)
  , contextReportTime
  , contextMergeDay
  , contextRepos
  , commentWithId
  , commentName
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), genericParseJSON, genericToJSON)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (find, findIndex)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Json (emptyWhenMissing, enumOptions, recordOptions)
import Dfreview.Text (day)
import GHC.Generics (Generic)

data CriterionKind = Deliverable | Acceptance
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON CriterionKind where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON CriterionKind where parseJSON = genericParseJSON (enumOptions "" '-')

-- | One thing the milestone is judged by. Deliverables are @D1@, @D2@, ...
-- and acceptance criteria @A1@, @A2@, ...
data Criterion = Criterion
  { criterionId :: Text
  , criterionKind :: CriterionKind
  , criterionText :: Text
  , criterionRaw :: Maybe Text
  -- ^ Its Markdown as written, where code keeps its backticks. For a
  -- sentence cut from prose or a table's cell, the same as
  -- 'criterionText'. 'Nothing' in a run folder that an older build wrote.
  , criterionLine :: Int
  -- ^ Its first line in the document it was read from.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Criterion where toJSON = genericToJSON (recordOptions "criterion")
instance FromJSON Criterion where parseJSON = genericParseJSON (recordOptions "criterion")

-- | The proposal file of the grant, as the Fund's repository holds it.
data Proposal = Proposal
  { proposalPr :: Int
  , proposalPath :: FilePath
  , proposalCommit :: Text
  -- ^ The commit the text was read at.
  , proposalText :: Text
  , proposalAuthor :: Text
  -- ^ The login that opened the proposal PR.
  , proposalMergedAt :: Maybe UTCTime
  -- ^ When the grant was approved. 'Nothing' for a PR that is not merged:
  -- nobody has approved its text.
  , proposalSection :: Maybe (Int, Int)
  -- ^ The first and last line of this milestone's section.
  , proposalParts :: [(Int, Int)]
  -- ^ The lines outside that section which hold criteria of this
  -- milestone: its entries in the proposal-wide acceptance section, the
  -- criteria there that name it, and at the last milestone those of the
  -- whole grant.
  , proposalOutside :: Maybe Text
  -- ^ What it says of this milestone in paragraphs outside its lists. They
  -- gave no criterion, so the comment shows them as not judged.
  , proposalGrant :: [Text]
  -- ^ The ids of the criteria that it sets for the whole grant, when this
  -- is its last milestone, which is judged by them.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Proposal where toJSON = genericToJSON (recordOptions "proposal")

-- | A proposal written by an older build has no @grant@; it reads as one
-- with none.
instance FromJSON Proposal where parseJSON = genericParseJSON (recordOptions "proposal") . emptyWhenMissing "grant"

-- | Where the criteria were read from.
data SpecSource
  = -- | The milestone's section of the approved proposal.
    FromProposal
  | -- | The issue body, with why the proposal was not used.
    FromIssue Text
  deriving stock (Eq, Show, Generic)

instance ToJSON SpecSource
instance FromJSON SpecSource

-- | What a milestone is judged by, and the proposal of its grant.
data Spec = Spec
  { specSource :: SpecSource
  , specMilestone :: Maybe Text
  -- ^ The milestone's number as the issue title writes it: @"2"@, @"3a"@.
  , specCriteria :: [Criterion]
  , specNotJudged :: [Text]
  -- ^ Criteria of the proposal that are set for another milestone or for
  -- the whole grant, and so get no verdict here. Each has its paragraphs
  -- and the items nested under it on lines of their own.
  , specProposal :: Maybe Proposal
  -- ^ The proposal that the issue names. It is there also when the criteria
  -- were read from the issue ('FromIssue'), if the Fund merged it.
  , specChampionLines :: [Text]
  -- ^ Every value the proposal states for its Champion field and its
  -- co-champion fields, as written, each kept apart: a champion is found in
  -- one statement, and of two statements joined only the first name is read.
  , specOrganization :: Maybe Text
  -- ^ The organization the proposal names, as written.
  , specNotes :: [Text]
  -- ^ Where the criteria were read, or why none could be, and what was left
  -- out of them: one sentence each, with or without its full stop.
  }
  deriving stock (Eq, Show, Generic)

-- | The proposal whose lines the criteria stand on; none when they were read
-- from the issue.
criteriaProposal :: Spec -> Maybe Proposal
criteriaProposal spec = case specSource spec of
  FromProposal -> specProposal spec
  FromIssue _ -> Nothing

instance ToJSON Spec where toJSON = genericToJSON (recordOptions "spec")
instance FromJSON Spec where parseJSON = genericParseJSON (recordOptions "spec")

-- | A comment of the delivery report, another one of the grantee's, or one
-- that another account posted before the report. Id 0 is the issue body.
data ReportComment = ReportComment
  { reportId :: Int
  , reportAuthor :: Text
  , reportCreatedAt :: UTCTime
  , reportEditedAt :: Maybe UTCTime
  , reportUrl :: Text
  , reportBody :: Text
  -- ^ Its text, with its HTML blocks written in Markdown. The lines that the
  -- review names are those of this text, not those of its source.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ReportComment where toJSON = genericToJSON (recordOptions "report")
instance FromJSON ReportComment where parseJSON = genericParseJSON (recordOptions "report")

-- | When the comment last said what it says now.
reportTime :: ReportComment -> UTCTime
reportTime c = fromMaybe (reportCreatedAt c) (reportEditedAt c)

-- | The accounts that wrote these comments, each once, in the order of
-- their first ones.
reportAuthors :: [ReportComment] -> [Text]
reportAuthors = nubOrd . map reportAuthor

-- | A delivered repository at the commit the review takes as delivered.
data Target = Target
  { targetRepo :: Text
  -- ^ @owner/name@
  , targetSha :: Text
  , targetHow :: Text
  -- ^ How the commit was chosen, in words: @"tag v1.2.0 named in the report"@.
  , targetGuessed :: Bool
  -- ^ No version the report names fixes the code, so this is the head at the
  -- report of the branch that its links name, or else of the default branch,
  -- or the last commit dated before it.
  , targetBeforeReport :: Bool
  -- ^ The commit's full hash in the report, or a time the team cannot set (a
  -- push, a check suite, a merge), shows the commit was there by the report's
  -- last change. Without either, nothing at this commit carries a Met.
  , targetAlsoNamed :: [NamedCommit]
  -- ^ The commits of the other versions the report names for the repository,
  -- and none when no version it names fixes the code.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Target where toJSON = genericToJSON (recordOptions "target")

-- | A target written by an older build has no @alsoNamed@; it reads as one
-- with none.
instance FromJSON Target where parseJSON = genericParseJSON (recordOptions "target") . emptyWhenMissing "alsoNamed"

-- | A commit that a report names.
data NamedCommit = NamedCommit
  { namedSha :: Text
  , namedHow :: Text
  -- ^ The report's words for it: @"release v1.2.0"@.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON NamedCommit where toJSON = genericToJSON (recordOptions "named")
instance FromJSON NamedCommit where parseJSON = genericParseJSON (recordOptions "named")

data IssueState = Open | Closed
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON IssueState where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON IssueState where parseJSON = genericParseJSON (enumOptions "" '-')

data IssueRef = IssueRef
  { issueRefNumber :: Int
  , issueRefTitle :: Text
  , issueRefUrl :: Text
  , issueRefState :: IssueState
  , issueRefBody :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON IssueRef where toJSON = genericToJSON (recordOptions "issueRef")
instance FromJSON IssueRef where parseJSON = genericParseJSON (recordOptions "issueRef")

-- | What the checks job read. The model passes and the verify job work from
-- this record, so every job judges the same inputs.
data Context = Context
  { contextIssue :: IssueRef
  , contextSpec :: Spec
  , contextDelivery :: [ReportComment]
  -- ^ The delivery report, or the grantee's comments read in its place, oldest first.
  , contextLater :: [ReportComment]
  -- ^ The grantee's comments after the report.
  , contextEarlier :: [ReportComment]
  -- ^ The grantee's other comments before the last one of the report, oldest
  -- first, where it may have posted what an item asks for.
  , contextOthers :: [ReportComment]
  -- ^ The comments posted on the issue before the report by accounts other
  -- than a bot, a grantee, the champion or a listed reviewer, and those of
  -- the last two that the report links, where an adopter may have confirmed.
  -- What their texts hide is taken out, and they are cut where they are too
  -- long together.
  , contextTargets :: [Target]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Context where toJSON = genericToJSON (recordOptions "context")

-- | A context written by an older build, which the eval may read from a
-- past run folder, has no @earlier@, and no @others@ or only the author and
-- the address of each; it reads as one with none.
instance FromJSON Context where
  parseJSON = genericParseJSON (recordOptions "context") . emptyWhenMissing "earlier" . emptyWhenMissing "others" . withoutBareOthers

-- | A context's JSON without its @others@ when these have no text.
withoutBareOthers :: Value -> Value
withoutBareOthers = \case
  Object context
    | Just (Array others) <- KeyMap.lookup "others" context
    , or [not (KeyMap.member "body" comment) | Object comment <- toList others] ->
        Object (KeyMap.delete "others" context)
  other -> other

-- | When the report was posted or last edited: the time delivered work is
-- held to. 'Nothing' when there is no report.
contextReportTime :: Context -> Maybe UTCTime
contextReportTime ctx = case contextDelivery ctx of
  [] -> Nothing
  comments -> Just (maximum (map reportTime comments))

-- | The day on which the proposal was merged, as @2026-05-01@. 'Nothing'
-- when the review has no proposal, or one that is not merged.
contextMergeDay :: Context -> Maybe Text
contextMergeDay ctx = day <$> (proposalMergedAt =<< specProposal (contextSpec ctx))

-- | The delivered repositories, each as @owner/name@.
contextRepos :: Context -> [Text]
contextRepos = map targetRepo . contextTargets

-- | The comment of the delivery report, or of the grantee's before or after
-- it, that has this id.
commentWithId :: Context -> Int -> Maybe ReportComment
commentWithId ctx ident = find ((== ident) . reportId) (contextDelivery ctx <> contextLater ctx <> contextEarlier ctx)

-- | What the review calls a comment of the grantee: the delivery report,
-- its place when the report is several comments, or its day when it came
-- before or after the report.
commentName :: Context -> ReportComment -> Text
commentName ctx comment = case findIndex ((== reportId comment) . reportId) delivery of
  Nothing -> "the grantee's " <> place <> " comment of " <> day (reportCreatedAt comment)
  Just 0 | length delivery == 1 -> "the delivery report"
  Just before -> "delivery comment " <> T.pack (show (before + 1))
  where
    delivery = contextDelivery ctx
    place = if comment `elem` contextEarlier ctx then "earlier" else "later"
