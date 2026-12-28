-- | What the dependencies gate read and what each of its checks answers.
--
-- These are the plain values the gate's pure decisions take: the settings
-- with their compiled patterns, the facts a gate gathered, the shape of an
-- open PR, a prior milestone, a blocker, a linked PR, and one check's
-- answer. The checks themselves live in "Dfreview.Gates.Deps".
module Dfreview.Gates.Deps.Types
  ( DepsSettings (..)
  , DepsFacts (..)
  , PriorRef (..)
  , Prior (..)
  , OpenPull (..)
  , Blocker (..)
  , LinkedPr (..)
  , CheckOutcome (..)
  ) where

import Data.Text (Text)
import Dfreview.GitHub (Issue (..), PullState (..))
import Dfreview.Regex (Regex)
import Dfreview.Types.Gate (GateLink (..), Level (..))
import Dfreview.Types.Milestone (Criterion (..), Proposal (..), ReportComment (..))

-- | The gate's settings, from its entry in the gate list, with its regular
-- expressions compiled.
data DepsSettings = DepsSettings
  { depsChecks :: [Text]
  -- ^ Which checks run, in the order of the file.
  , depsPriorPatterns :: [Regex]
  , depsIgnoreLine :: Regex
  -- ^ Lines that name a milestone without depending on it, about payment.
  , depsAcceptedLabels :: [Text]
  , depsPrLink :: Regex
  -- ^ A PR's address; needs groups named owner, repo and n.
  , depsCriterionLine :: Regex
  -- ^ A line about merging or upstream work.
  , depsMaxPrLinks :: Int
  }
  deriving Show

-- | What one check read, resolved.
data DepsFacts = DepsFacts
  { depsFactIssue :: Issue
  , depsFactProposal :: Maybe Proposal
  , depsFactOpenPulls :: Either Text [OpenPull]
  , depsFactPriors :: [Prior]
  , depsFactBlockers :: Either Text [Blocker]
  , depsFactLinked :: [LinkedPr]
  -- ^ Every linked PR found, with GitHub's answer for it, if any.
  , depsFactCriteria :: [Criterion]
  , depsFactReports :: [ReportComment]
  }

-- | A reference to a prior milestone that a line of the section or of the
-- issue body names.
data PriorRef = PriorRef
  { priorKey :: Text
  -- ^ @#<issue number>@, or @Milestone <number>@.
  , priorQuote :: Text
  -- ^ The line that names it.
  , priorSource :: Text
  -- ^ @proposal@ or @issue@.
  , priorIssueNumber :: Maybe Int
  , priorMilestone :: Maybe Text
  }
  deriving (Eq, Show)

-- | A prior milestone, with the issues found for it or why the bot could not
-- look them up.
data Prior = Prior
  { priorRef :: PriorRef
  , priorIssues :: Either Text [Issue]
  }
  deriving (Eq, Show)

-- | An open PR of the Fund repository, with the paths it changes.
data OpenPull = OpenPull
  { openPullNumber :: Int
  , openPullTitle :: Text
  , openPullUrl :: Text
  , openPullFiles :: [Text]
  , openPullAllRead :: Bool
  -- ^ Whether these are the paths of all files it changes, with the old path
  -- of a renamed one.
  }
  deriving (Eq, Show)

-- | A GitHub @blocked by@ link of the milestone issue.
data Blocker = Blocker
  { blockerRepo :: Text
  , blockerNumber :: Int
  , blockerUrl :: Text
  , blockerState :: Text
  , blockerTitle :: Text
  }
  deriving (Eq, Show)

-- | A PR that the milestone or the report links, with what the lines that link
-- it say of it and what GitHub answered.
data LinkedPr = LinkedPr
  { linkedPrRepo :: Text
  , linkedPrNumber :: Int
  , linkedPrUrl :: Text
  , linkedPrState :: Maybe PullState
  -- ^ 'Nothing' when the PR was not read.
  , linkedPrCalledClosed :: Bool
  -- ^ Whether it was found only on lines of the report, and each says that it
  -- was closed or not merged.
  }
  deriving (Eq, Show)

-- | One check's answer.
data CheckOutcome = CheckOutcome
  { checkLevel :: Level
  , checkSentences :: [Text]
  , checkLinks :: [GateLink]
  }
  deriving Show
