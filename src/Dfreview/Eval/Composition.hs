-- | Whether a Milestone 1 measurement measures what the proposal's
-- Milestone 1 row asks for: this milestone's own delivery, at least ten
-- milestones of other grants outside the held-out 20, and among those at
-- least three whose LocalNet steps the bot ran itself (REQ-2 of
-- docs/requirements-m1.md). The scorer counts correct lines; this module
-- says whether those lines are of the right milestones.
module Dfreview.Eval.Composition
  ( Measured (..)
  , Composition (..)
  , composition
  , Groups (..)
  , groupsOf
  , problemsOf
  , meetsComposition
  , countedLines
  , sameIssueProblems
  , ranOnLocalnet
  , showsLocalnet
  , minOtherGrants
  , minLocalnet
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), decodeStrict', genericParseJSON, genericToJSON)
import Data.Containers.ListUtils (nubOrdOn)
import Data.List (group, partition, sort, sortOn)
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Json (recordOptions)
import Dfreview.Text (plural, showText, wasWere)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Sandbox (Network (..), RunRecord (..), SandboxResult (..), Signed (..))
import GHC.Generics (Generic)

-- | The fewest milestones of other grants a Milestone 1 measurement needs.
minOtherGrants :: Int
minOtherGrants = 10

-- | The fewest of those on which the bot must have run LocalNet steps.
minLocalnet :: Int
minLocalnet = 3

-- | The run of one issue of a measurement.
data Measured = Measured
  { measuredIssue :: Int
  , measuredMilestone :: Maybe Text
  -- ^ The milestone key the frame, or else a ledger entry, gives the issue,
  -- which its twins share; 'Nothing' when neither gives one.
  , measuredRevealed :: Bool
  -- ^ The grader's second sheet exists, so the milestone's lines are scored.
  , measuredLocalnet :: Bool
  -- ^ The bot ran at least one step of this milestone on a LocalNet.
  , measuredStarter :: Maybe Text
  -- ^ Who started the run, as its start records it.
  , measuredTeamStaff :: Bool
  -- ^ The start found the starter to be staff of either team, or did not
  -- record whether they are.
  }
  deriving stock (Eq, Show)

-- | What a measurement is made of, and what it still lacks.
data Composition = Composition
  { compositionOwn :: [Int]
  -- ^ Scored milestones of this grant.
  , compositionOther :: [Int]
  -- ^ Scored milestones of other grants that count, one issue for each.
  , compositionLocalnet :: [Int]
  -- ^ Those of the other grants' milestones with LocalNet steps the bot ran.
  , compositionNotCounted :: [Int]
  -- ^ Scored milestones that are held out, are one of the two teams' own
  -- other than this grant's, or whose run staff of either team started,
  -- names nobody who started it or does not record whether staff did, and
  -- twins of a milestone that counts.
  , compositionUnrevealed :: [Int]
  -- ^ Milestones the grader has not yet seen the bot's lines of.
  , compositionProblems :: [Text]
  -- ^ Why the measurement is not yet enough; empty when it is.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Composition where toJSON = genericToJSON (recordOptions "composition")
instance FromJSON Composition where parseJSON = genericParseJSON (recordOptions "composition")

-- | Whether the measurement is enough for the Milestone 1 row.
meetsComposition :: Composition -> Bool
meetsComposition = null . compositionProblems

-- | The composition of a measurement, from this grant's own issues, the
-- issues of the two teams' own milestones, and the held-out issues with
-- their twins ('Nothing' while there is no draw).
composition :: Set Int -> Set Int -> Maybe (Set Int) -> [Measured] -> Composition
composition own teams heldOut measured =
  Composition
    { compositionOwn = issuesOf (groupOwn groups)
    , compositionOther = issuesOf (groupCounted groups)
    , compositionLocalnet = issuesOf (filter measuredLocalnet (groupCounted groups))
    , compositionNotCounted = issuesOf (groupExcluded groups <> groupNotByOutsider groups <> groupTwins groups)
    , compositionUnrevealed = issuesOf (groupUnrevealed groups)
    , compositionProblems = problemsOf heldOut groups
    }
  where
    groups = groupsOf own teams heldOut measured

-- | The runs of a measurement, sorted into what counts and why the rest
-- does not.
data Groups = Groups
  { groupOwn :: [Measured]
  -- ^ Scored runs of this grant's own milestones.
  , groupCounted :: [Measured]
  -- ^ Scored runs of other grants that count, one for each milestone.
  , groupExcluded :: [Measured]
  -- ^ Scored runs that are held out or of the two teams' own milestones.
  , groupNotByOutsider :: [Measured]
  -- ^ Scored runs that staff of either team started, that name nobody who
  -- started them, or whose start does not record whether staff did.
  , groupTwins :: [Measured]
  -- ^ Scored runs of a milestone that another run counts for.
  , groupUnrevealed :: [Measured]
  -- ^ Runs the grader has not yet seen the bot's lines of.
  }
  deriving stock (Eq, Show)

-- | Sort the runs of a measurement into 'Groups', from this grant's own
-- issues, the two teams' own, and the held-out ones with their twins.
groupsOf :: Set Int -> Set Int -> Maybe (Set Int) -> [Measured] -> Groups
groupsOf own teams heldOut measured =
  Groups
    { groupOwn = ownScored
    , groupCounted = counted
    , groupExcluded = excludedRuns
    , groupNotByOutsider = notByOutsider
    , groupTwins = [m | m <- countable, measuredIssue m `Set.notMember` countedIssues]
    , groupUnrevealed = notRevealed
    }
  where
    (scored, notRevealed) = partition measuredRevealed measured
    excluded n = any (Set.member n) heldOut || n `Set.member` teams
    (ownScored, notOwn) = partition ((`Set.member` own) . measuredIssue) scored
    (excludedRuns, allowed) = partition (excluded . measuredIssue) notOwn
    -- the proposal counts no run that either team's staff started, and a
    -- run that names nobody, or only an empty login, cannot show that no
    -- staff started it
    byOutsider m = any (not . T.null) (measuredStarter m) && not (measuredTeamStaff m)
    (countable, notByOutsider) = partition byOutsider allowed
    -- one issue stands for each milestone: one with LocalNet steps where
    -- there is one, so that the milestone keeps them
    counted = nubOrdOn milestoneOf (sortOn (\m -> (not (measuredLocalnet m), measuredIssue m)) countable)
    milestoneOf m = maybe (Left (measuredIssue m)) Right (measuredMilestone m)
    countedIssues = Set.fromList (map measuredIssue counted)

-- | Why a measurement of these groups is not yet enough for the Milestone 1
-- row; empty when it is. Without a draw ('Nothing'), nothing shows that the
-- scored milestones are outside the held-out 20.
problemsOf :: Maybe (Set Int) -> Groups -> [Text]
problemsOf heldOut groups =
  [ "This milestone's own delivery is not among the scored milestones."
  | null (groupOwn groups)
  ]
    <> [ "Only "
           <> plural (length other) "milestone"
           <> " of other grants "
           <> wasWere (length other)
           <> " scored; the Milestone 1 row needs at least "
           <> showText minOtherGrants
           <> "."
       | length other < minOtherGrants
       ]
    <> [ "The bot ran LocalNet steps on only "
           <> showText (length localnet)
           <> " of them; the Milestone 1 row needs at least "
           <> showText minLocalnet
           <> "."
       | length localnet < minLocalnet
       ]
    <> notCounting (groupExcluded groups) "held out, or one of the two teams' own milestones"
    <> notCounting (groupNotByOutsider groups) "staff of either team started the run, the run names nobody who started it, or its start does not record whether staff did"
    <> notCounting (groupTwins groups) "another scored issue of the same milestone counts"
    <> [ numbers unrevealed
           <> " "
           <> byCount unrevealed "has" "have"
           <> " no second sheet yet, so "
           <> byCount unrevealed "its" "their"
           <> " lines are not scored."
       | not (null unrevealed)
       ]
    <> [ "There is no draw yet, so nothing shows that the scored milestones are outside the held-out 20."
       | isNothing heldOut
       ]
  where
    other = groupCounted groups
    localnet = filter measuredLocalnet other
    unrevealed = issuesOf (groupUnrevealed groups)
    notCounting ms why = [numbers (issuesOf ms) <> " " <> byCount ms "does" "do" <> " not count: " <> why <> "." | not (null ms)]
    numbers ns = byCount ns "Issue " "Issues " <> T.intercalate ", " (map (\n -> "#" <> showText n) ns)
    -- the word for one, or else for any other number
    byCount xs one several = if length xs == 1 then one else several

-- | The issues of runs, the lowest number first.
issuesOf :: [Measured] -> [Int]
issuesOf = sort . map measuredIssue

-- | Of the runs, each with its lines' counts, the counts the Milestone 1
-- total adds up: those of the milestones the measurement counts.
countedLines :: Composition -> [(Measured, a)] -> [a]
countedLines made runs = [a | (m, a) <- runs, measuredIssue m `Set.member` counted]
  where
    counted = Set.fromList (compositionOwn made <> compositionOther made)

-- | Why the runs cannot be scored together: each issue that more than one of
-- them is of. The score takes one run folder for each issue, as a second
-- would add the issue's lines again.
sameIssueProblems :: [Measured] -> [Text]
sameIssueProblems runs =
  [ "more than one run folder is of issue " <> showText n <> ", and the score takes one for each issue"
  | (n : _ : _) <- group (issuesOf runs)
  ]

-- | Whether a test host's result shows a step that ran on a LocalNet: a
-- run on that network that started and ended as a pass or a failure. A
-- run that could show nothing of the delivery, for example because the
-- LocalNet did not start, is not one.
ranOnLocalnet :: Signed -> Bool
ranOnLocalnet signed = case decodeStrict' (TE.encodeUtf8 (signedPayload signed)) of
  Nothing -> False
  Just result -> any showsLocalnet (resultRuns result)

-- | Whether a run is a step that ran on a LocalNet: on that network, with a
-- log, and ended as a pass or a failure.
showsLocalnet :: RunRecord -> Bool
showsLocalnet run = recordNetwork run == Localnet && isJust (recordLog run) && recordStatus run /= Unverified
