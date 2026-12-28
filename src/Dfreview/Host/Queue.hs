-- | The plans the test host has taken, and the rules that decide what it
-- does with a new one: the same body again finds the plan it took, one plan
-- per run attempt, and at most six plans of one issue per UTC day. The
-- worker's order is here too, so that all of it can be tested without a
-- clock, a folder or a thread.
module Dfreview.Host.Queue
  ( -- * What the host keeps of a plan
    PlanState (..)
  , PlanRecord (..)
  , stateWord
  , isPlanId
  , planWords
  , journalLines

    -- * A restart
  , afterRestart
  , forget
  , foldersOfNoPlan

    -- * Taking a plan
  , plansPerIssuePerDay
  , dailyRefusal
  , PlanRequest (..)
  , takePlan

    -- * Running plans in order
  , startNext
  , finishPlan

    -- * Serving a result's files
  , servableLog
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON, withText)
import Data.List (find, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, utctDay)
import Dfreview.Host.Plan (commitRefusal)
import Dfreview.Json (recordOptions)
import Dfreview.Text (isHex)
import Dfreview.Types.Sandbox (LogFile (..), RunRecord (recordLog), SandboxResult (..))
import GHC.Generics (Generic)

-- | A plan's state, as @GET /v1/plans\/\<id\>@ reports it.
data PlanState
  = -- | Taken, and waiting for the worker.
    Queued
  | -- | The worker is running it.
    Running
  | -- | The run wrote its result.
    Done
  | -- | The run wrote none; 'planRecordError' says why.
    Failed
  deriving stock (Eq, Ord, Show, Enum, Bounded)

instance ToJSON PlanState where
  toJSON state = toJSON (stateWord state)

instance FromJSON PlanState where
  parseJSON = withText "a plan state" $ \word ->
    case stateFromWord word of
      Just state -> pure state
      Nothing -> fail ("unknown plan state: " <> T.unpack word)

-- | The plan state that a word names, or nothing for any other word.
stateFromWord :: Text -> Maybe PlanState
stateFromWord = \case
  "queued" -> Just Queued
  "running" -> Just Running
  "done" -> Just Done
  "failed" -> Just Failed
  _ -> Nothing

-- | The word the route answers with.
stateWord :: PlanState -> Text
stateWord = \case
  Queued -> "queued"
  Running -> "running"
  Done -> "done"
  Failed -> "failed"

-- | What the host keeps of a plan it took: what arrived, when, and how far
-- it got.
data PlanRecord = PlanRecord
  { planRecordId :: Text
  -- ^ The first 32 hex characters of the body's sha256.
  , planRecordIssue :: Int
  , planRecordRun :: Int
  , planRecordAttempt :: Int
  , planRecordBodySha256 :: Text
  , planRecordCommit :: Maybe Text
  -- ^ The commit of the bot that made the plan; none in a record that an
  -- older version of the host wrote.
  , planRecordAcceptedAt :: UTCTime
  , planRecordState :: PlanState
  , planRecordError :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON PlanRecord where
  toJSON = genericToJSON (recordOptions "planRecord")

instance FromJSON PlanRecord where
  parseJSON = genericParseJSON (recordOptions "planRecord")

-- | A plan's id: 32 hex characters.
isPlanId :: Text -> Bool
isPlanId = isHex 32

-- | A plan by its issue, run and attempt, for the journal. The id is left
-- out, since whoever knows it can read the plan's result and logs.
planWords :: Int -> Int -> Int -> Text
planWords issue run attempt =
  T.pack ("the plan of issue " <> show issue <> ", run " <> show run <> ", attempt " <> show attempt)

-- | The journal's lines for a change of the plans, one for each new or
-- changed plan: its state and, when it failed, the first line of why.
journalLines :: Map Text PlanRecord -> Map Text PlanRecord -> [Text]
journalLines before after =
  [line record | record <- Map.elems after, Map.lookup (planRecordId record) before /= Just record]
  where
    line record =
      planWords (planRecordIssue record) (planRecordRun record) (planRecordAttempt record)
        <> ": "
        <> stateWord (planRecordState record)
        <> maybe "" ((": " <>) . T.takeWhile (/= '\n') . T.replace (planRecordId record) "<id>") (planRecordError record)

-- | The plans after the host restarted, built from the given commit: a
-- plan that was running failed, since it may have left a half-finished
-- session and is not run again. A waiting plan still waits only if the bot
-- that made it was at that commit, and fails otherwise, since a host at
-- another commit could work out other commands than its review expects.
-- Done and failed plans are unchanged.
afterRestart :: Maybe Text -> Map Text PlanRecord -> Map Text PlanRecord
afterRestart own = Map.map restartOne
  where
    restartOne record
      | planRecordState record == Running =
          record
            { planRecordState = Failed
            , planRecordError = Just "The test host restarted while this plan ran."
            }
      | planRecordState record == Queued && isJust (commitRefusal own (planRecordCommit record)) =
          record
            { planRecordState = Failed
            , planRecordError = Just "The test host restarted at another commit of the bot while this plan waited."
            }
      | otherwise = record

-- | The plans worth keeping: the finished ones of the last 30 days, and all
-- the queued or running ones, whatever their age.
forget :: UTCTime -> Map Text PlanRecord -> Map Text PlanRecord
forget now = Map.filter keep
  where
    cutoff = addUTCTime (-(30 * 86400)) now
    keep record =
      planRecordState record `notElem` [Done, Failed]
        || planRecordAcceptedAt record >= cutoff

-- | The folders whose name is a plan's id, but of no plan the host keeps.
foldersOfNoPlan :: Map Text PlanRecord -> [Text] -> [Text]
foldersOfNoPlan plans names = [name | name <- names, isPlanId name, Map.notMember name plans]

-- | The plans of one issue the host takes in a UTC day.
plansPerIssuePerDay :: Int
plansPerIssuePerDay = 6

-- | Why another plan of an issue is not taken today: the host's own words
-- for the answer, or nothing when the day has room.
dailyRefusal :: Int -> Int -> Maybe Text
dailyRefusal taken cap
  | taken >= cap =
      Just
        ( "The test host has taken "
            <> T.pack (show cap)
            <> " plan"
            <> plural cap
            <> " of this issue today (UTC), its limit per issue."
        )
  | otherwise = Nothing
  where
    plural 1 = ""
    plural _ = "s"

-- | The plans of one issue accepted on the given plan's UTC day.
takenToday :: Map Text PlanRecord -> Int -> UTCTime -> Int
takenToday plans issue now =
  length
    [ r
    | r <- Map.elems plans
    , planRecordIssue r == issue
    , utctDay (planRecordAcceptedAt r) == utctDay now
    ]

-- | A plan the review asks the host to take.
data PlanRequest = PlanRequest
  { planRequestIssue :: Int
  , planRequestRun :: Int
  , planRequestAttempt :: Int
  , planRequestBodySha256 :: Text
  , planRequestCommit :: Maybe Text
  -- ^ The commit of the bot that made the plan, when the plan names it.
  }
  deriving stock (Eq, Show)

-- | The plan a request makes: the same run attempt with the same body
-- again finds the plan the host took the first time; another body for that
-- attempt is refused; a new plan is taken only within the day's limit,
-- with the commit of the bot that made it.
takePlan :: Map Text PlanRecord -> PlanRequest -> UTCTime -> Either Text PlanRecord
takePlan plans asked now =
  case [r | r <- Map.elems plans, planRecordRun r == planRequestRun asked, planRecordAttempt r == planRequestAttempt asked] of
    [taken]
      | planRecordBodySha256 taken == planRequestBodySha256 asked -> Right taken
      | otherwise -> Left "This run attempt has already sent another plan."
    [] -> case dailyRefusal (takenToday plans (planRequestIssue asked) now) plansPerIssuePerDay of
      Just refusal -> Left refusal
      Nothing ->
        Right
          PlanRecord
            { planRecordId = T.take 32 (planRequestBodySha256 asked)
            , planRecordIssue = planRequestIssue asked
            , planRecordRun = planRequestRun asked
            , planRecordAttempt = planRequestAttempt asked
            , planRecordBodySha256 = planRequestBodySha256 asked
            , planRecordCommit = planRequestCommit asked
            , planRecordAcceptedAt = now
            , planRecordState = Queued
            , planRecordError = Nothing
            }
    _ -> Left "This run attempt has already sent a plan."

-- | The waiting plan the host took first, marked as running, and the map
-- with it. Nothing when no plan waits.
startNext :: Map Text PlanRecord -> (Map Text PlanRecord, Maybe PlanRecord)
startNext plans =
  case sortOn planRecordAcceptedAt [r | r <- Map.elems plans, planRecordState r == Queued] of
    [] -> (plans, Nothing)
    (next : _) ->
      let running = next{planRecordState = Running}
       in (Map.insert (planRecordId running) running plans, Just running)

-- | What became of a plan: 'Nothing' when it wrote its result, or the reason
-- it wrote none.
finishPlan :: Text -> Maybe Text -> Map Text PlanRecord -> Map Text PlanRecord
finishPlan planId outcome =
  Map.adjust
    (\r -> r{planRecordState = maybe Done (const Failed) outcome, planRecordError = outcome})
    planId

-- | The file a result names, when it names one of that name. The route
-- serves no other name, whatever is on disk.
servableLog :: SandboxResult -> Text -> Maybe LogFile
servableLog result name =
  find ((== name) . logName) (mapMaybe recordLog (resultRuns result))
