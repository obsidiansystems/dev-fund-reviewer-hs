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
  , meetsComposition
  , countedLines
  , sameIssueProblems
  , ranOnLocalnet
  , minOtherGrants
  , minLocalnet
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), decodeStrict', genericParseJSON, genericToJSON)
import Data.Function (on)
import Data.List (nubBy, sort, sortOn)
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Json (recordOptions)
import Dfreview.Text (plural)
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
    { compositionOwn = ownScored
    , compositionOther = other
    , compositionLocalnet = localnet
    , compositionNotCounted = sort (notCounted <> notByOutsider <> twins)
    , compositionUnrevealed = unrevealed
    , compositionProblems =
        [ "This milestone's own delivery is not among the scored milestones."
        | null ownScored
        ]
          <> [ "Only "
                 <> plural (length other) "milestone"
                 <> " of other grants "
                 <> wasWere (length other)
                 <> " scored; the Milestone 1 row needs at least "
                 <> T.pack (show minOtherGrants)
                 <> "."
             | length other < minOtherGrants
             ]
          <> [ "The bot ran LocalNet steps on only "
                 <> T.pack (show (length localnet))
                 <> " of them; the Milestone 1 row needs at least "
                 <> T.pack (show minLocalnet)
                 <> "."
             | length localnet < minLocalnet
             ]
          <> notCounting notCounted "held out, or one of the two teams' own milestones"
          <> notCounting notByOutsider "staff of either team started the run, the run names nobody who started it, or its start does not record whether staff did"
          <> notCounting twins "another scored issue of the same milestone counts"
          <> [ numbers unrevealed
                 <> " "
                 <> (if length unrevealed == 1 then "has" else "have")
                 <> " no second sheet yet, so "
                 <> (if length unrevealed == 1 then "its" else "their")
                 <> " lines are not scored."
             | not (null unrevealed)
             ]
          <> [ "There is no draw yet, so nothing shows that the scored milestones are outside the held-out 20."
             | isNothing heldOut
             ]
    }
  where
    scored = [m | m <- measured, measuredRevealed m]
    unrevealed = sort [measuredIssue m | m <- measured, not (measuredRevealed m)]
    isOwn n = n `Set.member` own
    excluded n = maybe False (Set.member n) heldOut || (n `Set.member` teams && not (isOwn n))
    ownScored = sort [measuredIssue m | m <- scored, isOwn (measuredIssue m)]
    -- the proposal counts no run that either team's staff started, and a
    -- run that names nobody cannot show that no staff started it
    byOutsider m = isJust (measuredStarter m) && not (measuredTeamStaff m)
    countable = [m | m <- scored, not (isOwn (measuredIssue m)), not (excluded (measuredIssue m)), byOutsider m]
    -- one issue stands for each milestone: one with LocalNet steps where
    -- there is one, so that the milestone keeps them
    counted = nubBy ((==) `on` milestoneOf) (sortOn (\m -> (not (measuredLocalnet m), measuredIssue m)) countable)
    milestoneOf m = maybe (Left (measuredIssue m)) Right (measuredMilestone m)
    twins = sort [measuredIssue m | m <- countable, measuredIssue m `notElem` map measuredIssue counted]
    other = sort (map measuredIssue counted)
    localnet = sort [measuredIssue m | m <- counted, measuredLocalnet m]
    notCounted = sort [measuredIssue m | m <- scored, not (isOwn (measuredIssue m)), excluded (measuredIssue m)]
    notByOutsider = sort [measuredIssue m | m <- scored, not (isOwn (measuredIssue m)), not (excluded (measuredIssue m)), not (byOutsider m)]
    notCounting ns why = [numbers ns <> " " <> (if length ns == 1 then "does" else "do") <> " not count: " <> why <> "." | not (null ns)]
    wasWere n = if n == 1 then "was" else "were"
    numbers ns = (if length ns == 1 then "Issue " else "Issues ") <> T.intercalate ", " (map (\n -> "#" <> T.pack (show n)) ns)

-- | Of the runs, each with its lines' counts, the counts the Milestone 1
-- total adds up: those of the milestones the measurement counts.
countedLines :: Composition -> [(Measured, a)] -> [a]
countedLines made runs = [a | (m, a) <- runs, measuredIssue m `elem` compositionOwn made <> compositionOther made]

-- | Why the runs cannot be scored together: an issue that more than one of
-- them is of. The score takes one run folder for each issue, as a second
-- would add the issue's lines again.
sameIssueProblems :: [Measured] -> [Text]
sameIssueProblems runs =
  [ "more than one run folder is of issue " <> T.pack (show n) <> ", and the score takes one for each issue"
  | (n, next) <- zip issues (drop 1 issues)
  , n == next
  ]
  where
    issues = sort (map measuredIssue runs)

-- | Whether a test host's result shows a step that ran on a LocalNet: a
-- run on that network that started and ended as a pass or a failure. A
-- run that could show nothing of the delivery, for example because the
-- LocalNet did not start, is not one.
ranOnLocalnet :: Signed -> Bool
ranOnLocalnet signed = case decodeStrict' (TE.encodeUtf8 (signedPayload signed)) of
  Nothing -> False
  Just result ->
    any
      (\run -> recordNetwork run == Localnet && isJust (recordLog run) && recordStatus run /= Unverified)
      (resultRuns result)
