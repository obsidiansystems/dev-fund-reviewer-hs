-- | The events workflow's routing job: it reads one event of the Fund's
-- repository and decides what it starts.
--
-- The job reads only: the event's payload, the issue and its comments, the
-- bot's state in its own comment, the Fund's lists, the milestone's spec
-- and its grantee set. What it starts it leaves as two job outputs for the
-- workflow's other jobs: @runs@, the reviews to dispatch, and @acks@, the
-- comments to react to. It writes to GitHub itself never.
module Dfreview.Job.Route
  ( routeJob
  ) where

import Data.Aeson (FromJSON (..), Value, object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (parseEither)
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Dfreview.Artifact (writeOutput)
import Dfreview.Config (Root, fundRepo)
import Dfreview.Config.Limits (Limits (..), ReviewLimits (..), loadLimits)
import Dfreview.Fingerprint (normalize)
import Dfreview.GitHub (GitHub, Issue (..), describeError, ghGetAll)
import Dfreview.Json (encodePretty)
import Dfreview.Kind (isMilestoneIssue)
import Dfreview.Markdown (ownText)
import Dfreview.People (loadFundLists)
import Dfreview.Trigger
import Dfreview.Trigger.Facts (FactOptions (..), Facts (..), botLoginFor, readFacts, readFactsWithLists)
import Dfreview.Types.People (FundLists)
import Dfreview.Types.Run (Mode (..))
import System.Environment (lookupEnv)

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
    then routeDaily gh now botLogin label runsPerDay
    else case eventOf name value of
      Nothing -> writeOutputs [] []
      Just event -> routeEvent gh now botLogin label runsPerDay event

-- | Decide one event and write what it starts.
routeEvent :: GitHub -> UTCTime -> Text -> Text -> Int -> Event -> IO ()
routeEvent gh now botLogin label runsPerDay event = do
  facts <- readFacts gh (factOptions (eventIssueNumber event) now botLogin label runsPerDay)
  let who = factsWho facts
      decision = decide who event
      runs = [runValue (whoIssue who) start | Start start <- [decision]]
  writeOutputs runs (acksOf decision (eventCommentId event))

-- | The daily pass: open milestone issues of the Fund's repository that
-- changed in the last 48 hours, each decided by 'dailyDecision'. At most 50
-- runs, as the dispatch job's checks allow.
routeDaily :: GitHub -> UTCTime -> Text -> Text -> Int -> IO ()
routeDaily gh now botLogin label runsPerDay = do
  lists <- readLists gh
  let since = addUTCTime (-(48 * 3600)) now
  issues <- listIssues gh since
  let candidates = [issue | issue <- issues, isMilestoneIssue issue, issueUpdatedAt issue >= since]
  facts <- mapM (\issue -> readFactsWithLists gh (factOptions (issueNumber issue) now botLogin label runsPerDay) lists) candidates
  let runs =
        take
          50
          [ runValue (whoIssue (factsWho f)) start
          | f <- facts
          , Start start <- [dailyDecision (factsWho f) (whoReportHash (factsWho f))]
          ]
  writeOutputs runs []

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

-- The event from the payload ----------------------------------------------

-- | What the routing reads of the payload: only the fields 'eventOf' uses.
data Payload = Payload
  { payloadAction :: Maybe Text
  , payloadSender :: Maybe User
  , payloadIssue :: Maybe Value
  , payloadComment :: Maybe Value
  , payloadLabel :: Maybe Text
  , payloadBodyFrom :: Maybe Text
  -- ^ @changes.body.from@: the text an edit replaced.
  }

data User = User
  { userLogin :: Text
  , userBot :: Bool
  }

instance FromJSON Payload where
  parseJSON = withObject "event payload" $ \o -> do
    action <- o .:? "action"
    sender <- o .:? "sender"
    issue <- o .:? "issue"
    comment <- o .:? "comment"
    label <- o .:? "label" >>= maybe (pure Nothing) (withObject "label" (.: "name"))
    bodyFrom <- o .:? "changes" >>= maybe (pure Nothing) changedFrom
    pure
      Payload
        { payloadAction = action
        , payloadSender = sender
        , payloadIssue = issue
        , payloadComment = comment
        , payloadLabel = label
        , payloadBodyFrom = bodyFrom
        }
    where
      changedFrom = withObject "changes" $ \changes ->
        changes .:? "body" >>= maybe (pure Nothing) (withObject "body" (\body -> body .:? "from"))

instance FromJSON User where
  parseJSON = withObject "user" $ \o -> do
    login <- o .: "login"
    userType <- o .:? "type"
    pure User{userLogin = login, userBot = userType == Just ("Bot" :: Text)}

-- | The event an event name and payload are, or 'Nothing' when the event is
-- one the bot reads nothing from.
eventOf :: Text -> Payload -> Maybe Event
eventOf name payload = case name of
  "issue_comment" -> do
    issue <- payloadIssue payload
    comment <- payloadComment payload
    n <- number issue
    let user = payloadSender payload
    (cid, body, _author) <- commentOf comment
    case payloadAction payload of
      Just "created" -> Just (CommentCreated n cid body (fromUser user))
      Just "edited" -> Just (CommentEdited n cid body (fromUser user) (bodyChanged payload body))
      _ -> Nothing
  "issues" -> do
    issue <- payloadIssue payload
    n <- number issue
    let user = payloadSender payload
    case payloadAction payload of
      Just "opened" -> do
        (body, _author) <- bodyOf issue
        pure (IssueOpened n body (fromUser user))
      Just "edited" -> do
        (body, _author) <- bodyOf issue
        pure (IssueEdited n body (fromUser user) (bodyChanged payload body))
      Just "labeled" -> do
        label <- payloadLabel payload
        pure (IssueLabeled n (senderLogin (fromUser user)) label)
      _ -> Nothing
  "schedule" -> Just Daily
  _ -> Nothing

-- | Whether an edit changed the text the review reads.
bodyChanged :: Payload -> Text -> Bool
bodyChanged payload newText = case payloadBodyFrom payload of
  Just oldText -> normalize (ownText oldText) /= normalize (ownText newText)
  Nothing -> False

-- | The event's sender, as the payload's user gives it.
fromUser :: Maybe User -> Sender
fromUser user =
  Sender
    { senderLogin = maybe "" userLogin user
    , senderBot = maybe False userBot user
    }

-- | The issue's body and its author, as the payload's issue gives them.
bodyOf :: Value -> Maybe (Text, Text)
bodyOf value = case parseEither (withObject "issue" $ \o -> (,) <$> o .:? "body" .!= "" <*> o .: "user") value of
  Right (body, user) -> Just (body, userLogin user)
  Left _ -> Nothing

-- | A comment's id, body and author, as the payload's comment gives them.
commentOf :: Value -> Maybe (Int, Text, Text)
commentOf value = case parseEither (withObject "comment" $ \o -> (,,) <$> o .: "id" <*> o .:? "body" .!= "" <*> o .: "user") value of
  Right (cid, body, user) -> Just (cid, body, userLogin user)
  Left _ -> Nothing

-- | The issue's number, as the payload's issue gives it.
number :: Value -> Maybe Int
number value = either (const Nothing) Just (parseEither (withObject "issue" (.: "number")) value)

-- The outputs -------------------------------------------------------------

-- | The comment an ack reacts to, when the event made one.
eventCommentId :: Event -> Maybe Int
eventCommentId = \case
  CommentCreated _ cid _ _ -> Just cid
  CommentEdited _ cid _ _ _ -> Just cid
  _ -> Nothing

-- | The issue an event is on.
eventIssueNumber :: Event -> Int
eventIssueNumber = \case
  CommentCreated n _ _ _ -> n
  CommentEdited n _ _ _ _ -> n
  IssueOpened n _ _ -> n
  IssueEdited n _ _ _ -> n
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

-- | Write the job outputs: @runs@, the reviews to dispatch, and @acks@, the
-- comments to react to. An empty list is an output all the same, so the
-- workflow's @if@ sees it.
writeOutputs :: [Value] -> [Value] -> IO ()
writeOutputs runs acks = do
  writeOutput "runs" (outputText (encodePretty runs))
  writeOutput "acks" (outputText (encodePretty acks))
  where
    outputText = T.strip . decodeUtf8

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

readLists :: GitHub -> IO FundLists
readLists gh = do
  lists <- loadFundLists gh
  either (fail . T.unpack) pure lists

-- | Open issues of the Fund's repository, newest change first.
listIssues :: GitHub -> UTCTime -> IO [Issue]
listIssues gh since = do
  answer <- ghGetAll gh 5 path
  either (fail . T.unpack . describeError) pure answer
  where
    path =
      "repos/"
        <> fundRepo
        <> "/issues?state=open&sort=updated&direction=desc&since="
        <> T.pack (iso8601Show since)

environment :: String -> Text -> IO Text
environment name fallback = T.pack . fromMaybe (T.unpack fallback) <$> lookupEnv name
