-- | The shapes a decision takes, and the rules that build one from the
-- facts: a start request, a report change, a manual dispatch, a refusal,
-- and the grantee's run limit.
--
-- The event matrix that chooses between these rules is
-- "Dfreview.Trigger".
module Dfreview.Trigger.Decision
  ( -- * Words and marks
    Code (..)
  , Reaction (..)
  , reactionWord
  , Mark (..)
    -- * The decision
  , StartRequest (..)
  , Refusal (..)
  , Decision (..)
    -- * Building one
  , startRequest
  , reportChange
  , manualDispatch
  , admit
  , notMilestone
  , closed
  , notReport
  , nothingChanged
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Text (code)
import Dfreview.Trigger.Facts (Who (..), chargedToday, whoStartable)
import Dfreview.Types.People (Capacity (..))
import Dfreview.Types.Run (Mode (..), Trigger (..))

-- | Why nothing was started, in the words the job log shows.
data Code
  = -- | A run starts.
    CodeRun
  | -- | The comment is a @/wrong@ mark; the bot reacts to it.
    CodeMark
  | -- | The event is one the bot reads, and it starts nothing.
    CodeIgnored
  | -- | A bot account made the event.
    CodeBot
  | -- | The event is on a pull request.
    CodePullRequest
  | -- | Not a milestone issue.
    CodeNotMilestone
  | -- | The comment or body is not a delivery report.
    CodeNotReport
  | -- | The edit changed nothing the review reads.
    CodeNoChange
  | -- | Someone neither grantee nor listed reviewer asked for the run.
    CodeNotEligible
  | -- | A report by an account not linked to the grant.
    CodeUnlinked
  | -- | A grantee asked for a run on a closed issue.
    CodeClosed
  | -- | The grantee's charged runs of the day are used up.
    CodeQuota
  | -- | The grantee has no report on the issue yet.
    CodeNoReport
  | -- | The daily pass found the report as the posted review read it.
    CodeUnchanged
  deriving stock (Eq, Ord, Show)

-- | The reaction the ack job adds to the comment that made the event.
data Reaction = PlusOne | Eyes | Confused
  deriving stock (Eq, Show)

-- | The word GitHub's API takes for a reaction.
reactionWord :: Reaction -> Text
reactionWord = \case
  PlusOne -> "+1"
  Eyes -> "eyes"
  Confused -> "confused"

-- | A @/wrong@ mark: the line it names, who marked it, and whether it
-- counts toward the measurement (a listed reviewer's, outside the teams).
data Mark = Mark
  { markId :: Text
  , markBy :: Text
  , markCounts :: Bool
  }
  deriving stock (Eq, Show)

-- | What one event starts: a run, a mark to acknowledge, or nothing.
data Decision
  = -- | Start a run of the review workflow.
    Start StartRequest
  | -- | Nothing starts, and the reason says why in one plain sentence.
    No Refusal
  | -- | A @/wrong@ mark: the ack job adds a +1 to its comment.
    Marked Mark
  deriving stock (Eq, Show)

-- | A run that goes on: the trigger names how it came, the starter who is
-- charged or not for it, and @requestLink@ the report authors the run links
-- to the grant.
data StartRequest = StartRequest
  { requestTrigger :: Trigger
  , requestStarter :: Maybe Text
  , requestCharged :: Bool
  , requestForce :: Bool
  , requestCommentId :: Maybe Int
  , requestLink :: [Text]
  , requestReaction :: Maybe Reaction
  , requestMode :: Mode
  , requestReason :: Text
  -- ^ Why the run starts, in one plain sentence, as the job log shows it.
  }
  deriving stock (Eq, Show)

-- | Why nothing started, in one plain sentence, and the reaction the
-- starting comment gets instead of a run.
data Refusal = Refusal
  { refusalCode :: Code
  , refusalReason :: Text
  , refusalReaction :: Maybe Reaction
  }
  deriving stock (Eq, Show)

-- | Logins in backticks, so that nobody is notified: @`a`, `b`@.
codeList :: [Text] -> Text
codeList = T.intercalate ", " . map code

-- | A @/verify@ or the start label. A listed reviewer starts uncharged and
-- forced, and links the report authors the command names; a grantee starts
-- charged, on an open issue that has a report of the grantee set.
startRequest :: Who -> Trigger -> Text -> Maybe Int -> [Text] -> Decision
startRequest who trigger by commentId named
  | not (whoStartable who role) = notMilestone
  | role == AsOther = No (Refusal CodeNotEligible (via <> " by `" <> by <> "`, who is neither the grantee nor a listed reviewer, starts nothing.") Nothing)
  | role == AsGrantee && not (whoOpen who) = closed
  | role == AsGrantee && not (whoReported who) =
      No
        (Refusal CodeNoReport (via <> " by `" <> by <> "`, who is in the grantee set, starts no review: no delivery report of the grantee set is on this issue yet. The report starts the review once it is posted.") (if trigger == ByCommand then Just Confused else Nothing))
  | otherwise =
      admit
        who
        StartRequest
          { requestTrigger = trigger
          , requestStarter = Just by
          , requestCharged = role /= AsReviewer
          , requestForce = role == AsReviewer
          , requestCommentId = commentId
          , requestLink = link
          , requestReaction = if trigger == ByCommand then Just Eyes else Nothing
          , requestMode = Review
          , requestReason = T.unwords (said <> linkNotes)
          }
  where
    role = whoCapacity who by
    -- a report author is linked only when the reviewer names them, and only
    -- when they posted a report here; the rest are named as not linked
    linked = [T.toLower a | a <- named, role == AsReviewer, whoPostedReport who (T.toLower a)]
    refused = [T.toLower a | a <- named, role == AsReviewer, not (whoPostedReport who (T.toLower a))]
    said =
      [ if trigger == ByCommand
          then "`/verify` by `" <> by <> "`."
          else "Start label added by `" <> by <> "`."
      ]
    linkNotes =
      ["Linked to the grant: " <> codeList linked <> "." | not (null linked)]
        <> ["Not linked, as no delivery report of theirs is on this issue: " <> codeList refused <> "." | not (null refused)]
    link = linked
    via = if trigger == ByCommand then "`/verify`" else "The start label"

-- | A report posted or edited. The grantee set's starts a charged run on an
-- open issue; a listed reviewer's starts nothing, for the reviewer answers
-- a report rather than writes one; a report by an account outside the grant
-- and the reviewers asks the listed reviewers to link it.
reportChange :: Who -> Trigger -> Text -> Maybe Int -> Decision
reportChange who trigger by commentId = case whoCapacity who by of
  AsGrantee
    | not (whoOpen who) -> closed
    | otherwise ->
        admit
          who
          StartRequest
            { requestTrigger = trigger
            , requestStarter = Just by
            , requestCharged = True
            , requestForce = False
            , requestCommentId = commentId
            , requestLink = []
            , requestReaction = Nothing
            , requestMode = Review
            , requestReason = "Delivery report " <> what <> " by `" <> by <> "`."
            }
  AsReviewer -> No (Refusal CodeIgnored ("A delivery report by `" <> by <> "`, who is a listed reviewer, starts no review.") Nothing)
  AsOther ->
    No
      ( Refusal
          CodeUnlinked
          ( "A delivery report by `"
              <> by
              <> "` was found. This account is not linked to the grant. A listed reviewer can link it and start the review with `/verify @"
              <> by
              <> "`."
          )
          Nothing
      )
  where
    what = if trigger == ByReport then "posted" else "edited"

-- | @workflow_dispatch@ of the review workflow: whoever dispatched it
-- starts the run, charged when they are in the grantee set, forced when
-- they are not or the run is a measurement.
manualDispatch :: Who -> Maybe Text -> Mode -> Maybe Int -> Decision
manualDispatch who actor mode commentId
  | not (whoStartable who role) = notMilestone
  | role == AsGrantee && not (whoOpen who) = closed
  | otherwise =
      admit
        who
        StartRequest
          { requestTrigger = ByManual
          , requestStarter = actor
          , requestCharged = role == AsGrantee
          , requestForce = role /= AsGrantee || mode == Measure
          , requestCommentId = commentId
          , requestLink = []
          , requestReaction = Nothing
          , requestMode = mode
          , requestReason = "Manual run" <> maybe "" (\name -> " by `" <> name <> "`") actor
          }
  where
    role = maybe AsOther (whoCapacity who) actor

-- | A run that may start, after the grantee's run limit: a charged start
-- beyond the day's limit starts none, and a @/verify@ gets the confused
-- reaction instead of the eyes.
admit :: Who -> StartRequest -> Decision
admit who start
  | requestCharged start && chargedToday who >= whoRunsPerDay who =
      No
        ( Refusal
            CodeQuota
            ( "Run limit reached: "
                <> T.pack (show (whoRunsPerDay who))
                <> " runs a day per milestone (UTC). The daily pass picks up later changes, and a listed reviewer can run `/verify`."
            )
            (if requestTrigger start == ByCommand then Just Confused else Nothing)
        )
  | otherwise = Start start

-- | Not a milestone issue, for every rule that needs one.
notMilestone :: Decision
notMilestone = No (Refusal CodeNotMilestone "Not a milestone issue." Nothing)

-- | The grantee's rule on a closed issue.
closed :: Decision
closed = No (Refusal CodeClosed "The issue is closed. The grantee can start a review only on an open issue." Nothing)

-- | A text that is not a delivery report.
notReport :: Decision
notReport = No (Refusal CodeNotReport "The comment is not a delivery report." Nothing)

-- | An edit that changed nothing the review reads.
nothingChanged :: Decision
nothingChanged = No (Refusal CodeNoChange "The edit changed nothing the review reads." Nothing)
