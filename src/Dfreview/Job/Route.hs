-- | The events workflow's routing job: it reads one event of the Fund's
-- repository and decides what it starts.
--
-- The job reads only: the event's payload, the issue and its comments, the
-- bot's state in its own comment, the Fund's lists, the milestone's spec
-- and its grantee set. What it starts it leaves as three job outputs for
-- the workflow's other jobs: @runs@, the reviews to dispatch, @acks@, the
-- comments to react to, and @unlinked@, the status line to write for a
-- delivery report by an account not linked to the grant; the daily pass
-- also leaves @skipped@, whether it skipped an issue it could not read. It
-- writes to GitHub itself never.
module Dfreview.Job.Route
  ( routeJob
  , dailyDecisions
  , runsOf
  , skippedLine
  , decisionLine
  , startLine
  , readFailure
  , unlinkedOf
  , outputJson
  ) where

import Control.Exception (SomeAsyncException, SomeException, displayException, fromException, tryJust)
import Data.Aeson (Value, object, toJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as BL
import Data.Either (partitionEithers)
import Data.List (mapAccumL)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Dfreview.Artifact (writeOutput)
import Dfreview.Config (Root, fundRepo)
import Dfreview.Config.Limits (Limits (..), ReviewLimits (..), loadLimits)
import Dfreview.GitHub (GitHub, Issue (..), describeError, ghGetAll)
import Dfreview.Json (canonicalJson)
import Dfreview.Kind (isMilestoneIssue)
import Dfreview.People (loadFundLists)
import Dfreview.Text (firstLine, plural)
import Dfreview.Trigger
import Dfreview.Trigger.Decision (refuse)
import Dfreview.Trigger.Facts (FactOptions (..), Facts (..), botLoginFor, readFacts, readFactsWithLists)
import Dfreview.Trigger.Payload (Payload, eventOf)
import Dfreview.Types.People (FundLists)
import Dfreview.Types.Run (Mode (..))
import System.Environment (lookupEnv)
import System.IO (stderr)

-- The job -----------------------------------------------------------------

-- | Read the event from @GITHUB_EVENT_NAME@ and the file
-- @GITHUB_EVENT_PATH@ names, and write its job outputs.
routeJob :: Root -> GitHub -> IO ()
routeJob root gh = do
  name <- environment "GITHUB_EVENT_NAME" ""
  path <- lookupEnv "GITHUB_EVENT_PATH"
  value <- readPayload path
  slug <- environment "DFREVIEW_APP_SLUG" "dev-fund-reviewer"
  label <- environment "DFREVIEW_LABEL" ""
  now <- getCurrentTime
  limits <- loadLimits root
  let botLogin = botLoginFor slug
      runsPerDay = reviewRunsPerDay (limitsReview limits)
  if name == "schedule"
    then routeDaily root gh now botLogin label runsPerDay
    else case eventOf name value of
      Nothing -> writeOutputs [] [] []
      Just event -> routeEvent root gh now botLogin label runsPerDay event

-- | Decide one event and write what it starts.
routeEvent :: Root -> GitHub -> UTCTime -> Text -> Text -> Int -> Event -> IO ()
routeEvent root gh now botLogin label runsPerDay event = do
  facts <- readFacts root gh (factOptions (eventIssueNumber event) now botLogin label runsPerDay)
  let who = factsWho facts
      decision = decide who event
  writeOutputs (runsOf [(whoIssue who, decision)]) (acksOf decision (eventCommentId event)) (unlinkedOf who event decision)
  TIO.hPutStrLn stderr (decisionLine (whoIssue who) decision)

-- | The daily pass: open milestone issues of the Fund's repository that
-- changed in the last 48 hours, each decided by 'dailyDecisions'. An issue
-- that cannot be read is skipped with an error that names it, so that it
-- does not stop the pass for the others; @skipped@ then has the dispatch
-- job fail the run once it has dispatched theirs.
routeDaily :: Root -> GitHub -> UTCTime -> Text -> Text -> Int -> IO ()
routeDaily root gh now botLogin label runsPerDay = do
  lists <- readLists root gh
  let since = addUTCTime (-(48 * 3600)) now
  issues <- listIssues gh since
  let candidates = [issue | issue <- issues, isMilestoneIssue issue, issueUpdatedAt issue >= since]
  (unread, known) <- partitionEithers <$> mapM (readWho lists) candidates
  let decisions = dailyDecisions known
  writeOutputs (runsOf decisions) [] []
  writeOutput "skipped" (if null unread then "false" else "true")
  mapM_ (TIO.hPutStrLn stderr) (map (uncurry decisionLine) decisions <> map (uncurry skippedLine) unread)
  where
    readWho lists issue = do
      outcome <- tryJust readFailure (readFactsWithLists gh (factOptions (issueNumber issue) now botLogin label runsPerDay) lists)
      pure $ case outcome of
        Left problem -> Left (issueNumber issue, T.pack (displayException problem))
        Right facts -> Right (factsWho facts)

-- | What the daily pass decides on each issue it could read, by the issue's
-- number. At most 'dailyStarts' reviews start.
dailyDecisions :: [Who] -> [(Int, Decision)]
dailyDecisions known = snd (mapAccumL capped 0 [(whoIssue who, decide who Daily) | who <- known])
  where
    capped started (n, decision) = case decision of
      Start _
        | started == dailyStarts -> (started, (n, noneLeft))
        | otherwise -> (started + 1, (n, decision))
      _ -> (started, (n, decision))
    noneLeft = refuse CodeCapped ("The daily pass starts at most " <> plural dailyStarts "review" <> ".") Nothing

-- | The most reviews one daily pass starts, as the dispatch job's checks allow.
dailyStarts :: Int
dailyStarts = 50

-- | The runs that these decisions dispatch, each decision with the number of
-- its issue.
runsOf :: [(Int, Decision)] -> [Value]
runsOf decisions = [runValue n start | (n, Start start) <- decisions]

-- | The error line for an issue the daily pass skips, as it could not be
-- read, which GitHub shows on the run. It is one line, so that nothing the
-- read gave can start a workflow command.
skippedLine :: Int -> Text -> Text
skippedLine n why = "::error::Daily pass: issue " <> T.pack (show n) <> " is skipped, as it could not be read: " <> firstLine why

-- | What the job log says of a decision on an issue.
decisionLine :: Int -> Decision -> Text
decisionLine n = \case
  Start start -> startLine n True (requestReason start)
  No refusal -> startLine n False (refusalReason refusal)
  Marked _ -> startLine n False "The comment is a /wrong mark."

-- | The line of the job log that says whether a review of an issue starts,
-- and why. It is one line, so that nothing in the reason can start a
-- workflow command.
startLine :: Int -> Bool -> Text -> Text
startLine n starts why = firstLine ("Issue " <> T.pack (show n) <> ": " <> (if starts then "a" else "no") <> " review starts. " <> why)

-- | A failed read of an issue, which the daily pass skips: any exception
-- the read throws but an asynchronous one, such as an interrupt outside a
-- request to GitHub, which stops the pass. During a request the GitHub
-- client takes an interrupt for a failed request, and the pass goes on.
readFailure :: SomeException -> Maybe SomeException
readFailure problem = case fromException problem of
  Just (_ :: SomeAsyncException) -> Nothing
  Nothing -> Just problem

factOptions :: Int -> UTCTime -> Text -> Text -> Int -> FactOptions
factOptions n now botLogin label runsPerDay =
  FactOptions
    { factIssue = n
    , factBotLogin = botLogin
    , factStartLabel = label
    , factNow = now
    , factAsOf = Nothing
    , factMode = Review
    , factRunsPerDay = runsPerDay
    }

-- The outputs -------------------------------------------------------------

-- | The comment an ack reacts to, when the event made one.
eventCommentId :: Event -> Maybe Int
eventCommentId = \case
  CommentCreated _ cid _ _ -> Just cid
  CommentEdited _ cid _ -> Just cid
  _ -> Nothing

-- | Who wrote the text of an event, the comment or the issue body,
-- whoever made the event.
eventAuthor :: Event -> Maybe Text
eventAuthor = \case
  CommentCreated _ _ _ author -> Just (senderLogin author)
  CommentEdited _ _ edit -> Just (editAuthor edit)
  IssueOpened _ _ author -> Just (senderLogin author)
  IssueEdited _ edit -> Just (editAuthor edit)
  _ -> Nothing

-- | The issue an event is on.
eventIssueNumber :: Event -> Int
eventIssueNumber = \case
  CommentCreated n _ _ _ -> n
  CommentEdited n _ _ -> n
  IssueOpened n _ _ -> n
  IssueEdited n _ -> n
  IssueLabeled n _ _ -> n
  Daily -> 0
  ManualDispatch n _ _ _ -> n

-- | The reactions a decision adds to the comment that made the event: a
-- mark gets a +1, a refused command or start gets the reaction it names.
acksOf :: Decision -> Maybe Int -> [Value]
acksOf decision cid = case (decision, cid) of
  (Marked _, Just comment) -> [ackValue comment "+1"]
  (No refusal, Just comment) -> [ackValue comment (reactionWord reaction) | Just reaction <- [refusalReaction refusal]]
  _ -> []

-- | The status line a decision asks the ack job to write: for a delivery
-- report by an account not linked to the grant, on an issue where the
-- grantee set has none, the issue, the account, which is the text's
-- author, and whether a listed reviewer's @/verify@ would link it. A text
-- a bot wrote gets none, whoever edited it.
unlinkedOf :: Who -> Event -> Decision -> [Value]
unlinkedOf who event decision = case (decision, eventAuthor event) of
  (No refusal, Just login)
    | refusalCode refusal == CodeUnlinked
    , not (whoReported who)
    , not (whoByBot who (Sender login False)) ->
        [object ["issue" .= whoIssue who, "login" .= login, "linkable" .= whoPostedReport who login]]
  _ -> []

-- | One run for the dispatch job, as its JSON object.
runValue :: Int -> StartRequest -> Value
runValue n start =
  object
    [ "issue" .= n
    , "trigger" .= requestTrigger start
    , "actor" .= fromMaybe "" (requestStarter start)
    , "comment_id" .= requestCommentId start
    , "mode" .= modeWord (requestMode start)
    ]

-- | One ack for the ack job, as its JSON object.
ackValue :: Int -> Text -> Value
ackValue cid content =
  object ["comment" .= cid, "content" .= content]

-- | Write the job outputs: @runs@, the reviews to dispatch, @acks@, the
-- comments to react to, and @unlinked@, the status line to write. An empty
-- list is an output all the same, so the workflow's @if@ sees it.
writeOutputs :: [Value] -> [Value] -> [Value] -> IO ()
writeOutputs runs acks unlinked = do
  writeOutput "runs" (outputJson runs)
  writeOutput "acks" (outputJson acks)
  writeOutput "unlinked" (outputJson unlinked)

-- | A list as the text of a job output: JSON on one line, because a job
-- output ends at its first line break.
outputJson :: [Value] -> Text
outputJson = decodeUtf8 . canonicalJson . toJSON

-- | @review@ or @measure@, as the workflow's input names it.
modeWord :: Mode -> Text
modeWord = \case
  Review -> "review"
  Measure -> "measure"

-- The reads the route makes -----------------------------------------------

readPayload :: Maybe FilePath -> IO Payload
readPayload Nothing = fail "set GITHUB_EVENT_PATH"
readPayload (Just path) = do
  bytes <- BL.readFile path
  either (fail . ("the event payload could not be read: " <>)) pure (Aeson.eitherDecode bytes)

readLists :: Root -> GitHub -> IO FundLists
readLists root gh = do
  lists <- loadFundLists root gh
  either (fail . T.unpack) pure lists

-- | Open issues of the Fund's repository, oldest change first: when the
-- limits leave some out, these are the ones the next pass still finds.
listIssues :: GitHub -> UTCTime -> IO [Issue]
listIssues gh since = do
  answer <- ghGetAll gh 5 path
  either (fail . T.unpack . describeError) pure answer
  where
    path =
      "repos/"
        <> fundRepo
        <> "/issues?state=open&sort=updated&direction=asc&since="
        <> T.pack (iso8601Show since)

environment :: String -> Text -> IO Text
environment name fallback = T.pack . fromMaybe (T.unpack fallback) <$> lookupEnv name
