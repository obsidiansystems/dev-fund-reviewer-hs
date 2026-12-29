-- | What the trigger decides for one event, and the rules that make the
-- decision: a request to start a review, a delivery report posted or
-- edited, a manual dispatch of the workflow, and the grantee's daily run
-- limit. Each refusal comes with one plain sentence that the job log
-- shows.
--
-- Which rule applies to which GitHub event is decided in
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
  , reportEdit
  , manualDispatch
  , admit
  , refuse
  , notMilestone
  , closed
  , notReport
  , nothingChanged
  , refusedReaction
  ) where

import Control.Monad (guard)
import Data.Containers.ListUtils (nubOrd)
import Data.List (partition)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Text (code)
import Dfreview.Trigger.Facts (Who (..), chargedToday, whoStartable)
import Dfreview.Trigger.Status (reviewerOrChampion, unlinkedLine)
import Dfreview.Types.People (Capacity (..))
import Dfreview.Types.Run (Mode (..), Trigger (..))

-- | The reason code of a decision.
data Code
  = -- | A run starts.
    CodeRun
  | -- | The comment is a @/wrong@ mark; the bot reacts to it.
    CodeMark
  | -- | The event is one the bot reads, and it starts nothing.
    CodeIgnored
  | -- | A bot account made the event.
    CodeBot
  | -- | Not a milestone issue.
    CodeNotMilestone
  | -- | The comment or body is not a delivery report.
    CodeNotReport
  | -- | The edit changed nothing the review reads.
    CodeNoChange
  | -- | Someone who is neither a grantee, a listed reviewer nor the champion
    -- asked for the run, or edited the grantee set's report.
    CodeNotEligible
  | -- | A report by an account not linked to the grant.
    CodeUnlinked
  | -- | A grantee asked for a run on a closed issue.
    CodeClosed
  | -- | The grantee's charged runs of the day are used up.
    CodeQuota
  | -- | The bot's reviews of the day, on all issues, or those of one daily
    -- pass are used up.
    CodeCapped
  | -- | The grantee has no report on the issue yet.
    CodeNoReport
  | -- | The posted review has read the report as it stands now.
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

-- | A @/wrong@ mark: the id of the line it disputes, who wrote it, and
-- whether it counts toward the measurement. Only a listed reviewer's mark
-- counts, and only when the reviewer is not on a grantee team.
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

-- | A run that will start.
data StartRequest = StartRequest
  { requestTrigger :: Trigger
  -- ^ What kind of event started it.
  , requestStarter :: Maybe Text
  -- ^ The login that started it, when there is one.
  , requestCharged :: Bool
  -- ^ Whether the run counts against the grantee's daily limit.
  , requestForce :: Bool
  -- ^ Whether the run goes ahead even if the report has not changed.
  , requestCommentId :: Maybe Int
  -- ^ The comment that started it, which gets the reaction.
  , requestLink :: [Text]
  -- ^ Report authors a listed reviewer linked to the grant for this run.
  , requestReaction :: Maybe Reaction
  , requestMode :: Mode
  , requestReason :: Text
  -- ^ Why the run starts, in one plain sentence, as the job log shows it.
  }
  deriving stock (Eq, Show)

-- | Why nothing started, in one plain sentence, and the reaction the
-- comment that asked gets instead of a run.
data Refusal = Refusal
  { refusalCode :: Code
  , refusalReason :: Text
  , refusalReaction :: Maybe Reaction
  }
  deriving stock (Eq, Show)

-- | Logins in backticks, so that nobody is notified: @`a`, `b`@.
codeList :: [Text] -> Text
codeList = T.intercalate ", " . map code

-- | A @/verify@ command or the start label. A listed reviewer's request
-- does not count against the daily limit and runs even when nothing
-- changed; it also links to the grant the accounts outside it that the
-- command names and that posted a report there or a comment in place of
-- one ('whoPostedReport'). A grantee's request counts against the limit,
-- and needs an open issue that already has a report from the grantee set.
startRequest :: Who -> Trigger -> Text -> Maybe Int -> [Text] -> Decision
startRequest who trigger by commentId named
  | not (whoStartable who role) = notMilestone
  | role == AsOther = notEligible via by
  | role == AsGrantee && not (whoOpen who) = closed trigger
  | role == AsGrantee && not (whoReported who) =
      refuse
        CodeNoReport
        (via <> " by `" <> by <> "`, who is in the grantee set, starts no review: no delivery report of the grantee set is on this issue yet. The report starts the review once it is posted.")
        (refusedReaction trigger)
  | otherwise =
      admit
        who
        StartRequest
          { requestTrigger = trigger
          , requestStarter = Just by
          , requestCharged = role /= AsReviewer
          , requestForce = role == AsReviewer
          , requestCommentId = commentId
          , requestLink = linked
          , requestReaction = if trigger == ByCommand then Just Eyes else Nothing
          , requestMode = Review
          , requestReason = T.unwords (said <> linkNotes)
          }
  where
    role = whoCapacity who by
    -- A named account outside the grant is linked only if it posted a report
    -- on this issue or a comment in place of one; the others are listed as
    -- not linked. A listed reviewer or a grantee is neither, since a reviewer
    -- linked to the grant would no longer count as a reviewer.
    (linked, refused) = partition (whoPostedReport who) (nubOrd [T.toLower a | a <- named, role == AsReviewer, whoCapacity who a == AsOther])
    said =
      [ if trigger == ByCommand
          then "`/verify` by `" <> by <> "`."
          else "Start label added by `" <> by <> "`."
      ]
    linkNotes =
      ["Linked to the grant: " <> codeList linked <> "." | not (null linked)]
        <> ["Not linked, as the review would read no delivery report of theirs on this issue: " <> codeList refused <> "." | not (null refused)]
    via = if trigger == ByCommand then "`/verify`" else "The start label"

-- | A delivery report posted, or the grantee set's report edited, by this
-- account. One from the grantee set starts a run on an open issue, which
-- counts against the daily limit. A listed reviewer's edit starts a run
-- that does not count. A report a listed reviewer posts starts nothing,
-- since reviewers answer reports rather than write them. Any other
-- account's edit starts nothing, and its report asks a listed reviewer to
-- link it to the grant when the review would then read the report.
reportChange :: Who -> Trigger -> Text -> Maybe Int -> Decision
reportChange who trigger by commentId = case role of
  AsGrantee
    | not (whoOpen who) -> closed trigger
    | otherwise -> admit who run
  AsReviewer
    | edited -> admit who run
    | otherwise ->
        refuse CodeIgnored ("A delivery report by `" <> by <> "`, who is a " <> reviewerOrChampion <> ", starts no review.") Nothing
  AsOther
    | edited -> notEligible "An edit" by
    | otherwise -> refuse CodeUnlinked (unlinkedLine by (reviewerOrChampion <$ guard (whoPostedReport who by))) Nothing
  where
    role = whoCapacity who by
    edited = trigger == ByReportEdit
    what = if edited then "edited" else "posted"
    run =
      StartRequest
        { requestTrigger = trigger
        , requestStarter = Just by
        , requestCharged = role == AsGrantee
        , requestForce = False
        , requestCommentId = commentId
        , requestLink = []
        , requestReaction = Nothing
        , requestMode = Review
        , requestReason = "Delivery report " <> what <> " by `" <> by <> "`."
        }

-- | A delivery report edited: who edited it, and who wrote it. Only a text
-- of the grantee set is the report, and an edit of one is a report change
-- by the editor. An edit of any other text starts nothing: one by a listed
-- reviewer says so, and any other is refused as the text would be if its
-- author posted it.
reportEdit :: Who -> Text -> Text -> Maybe Int -> Decision
reportEdit who editor author commentId
  | whoCapacity who author == AsGrantee = reportChange who ByReportEdit editor commentId
  | whoCapacity who editor == AsReviewer =
      refuse CodeIgnored ("An edit by `" <> editor <> "`, who is a " <> reviewerOrChampion <> ", of " <> what <> " starts no review.") Nothing
  | otherwise = reportChange who ByReport author commentId
  where
    what = maybe "an issue body" (const "a comment") commentId <> " outside the grantee set"

-- | A manual dispatch (@workflow_dispatch@) of the review workflow. The
-- run counts against the daily limit when the person who dispatched it
-- is in the grantee set. It runs even when nothing changed when they are
-- not, or when the run is a measurement.
manualDispatch :: Who -> Maybe Text -> Mode -> Maybe Int -> Decision
manualDispatch who actor mode commentId
  | not (whoStartable who role) = notMilestone
  | role == AsGrantee && not (whoOpen who) = closed ByManual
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

-- | Apply the grantee's daily run limit. A run that counts against the
-- limit, once the day's runs are used up, does not start; a @/verify@
-- then gets the confused reaction instead of the eyes.
admit :: Who -> StartRequest -> Decision
admit who start
  | requestCharged start && chargedToday who >= whoRunsPerDay who =
      refuse
        CodeQuota
        ( "Run limit reached: "
            <> T.pack (show (whoRunsPerDay who))
            <> " runs a day per milestone (UTC). The daily pass picks up later changes, and a "
            <> reviewerOrChampion
            <> " can run `/verify`."
        )
        (refusedReaction (requestTrigger start))
  | otherwise = Start start

-- | A refusal with its code, its sentence and the reaction, if any.
refuse :: Code -> Text -> Maybe Reaction -> Decision
refuse reasonCode reason reaction =
  No Refusal{refusalCode = reasonCode, refusalReason = reason, refusalReaction = reaction}

-- | The reaction to a request that starts nothing: a @/verify@ gets the
-- confused one, and no other trigger has a comment that asks.
refusedReaction :: Trigger -> Maybe Reaction
refusedReaction trigger = Confused <$ guard (trigger == ByCommand)

-- | Not a milestone issue, for every rule that needs one.
notMilestone :: Decision
notMilestone = refuse CodeNotMilestone "Not a milestone issue." Nothing

-- | A grantee asked for a run on a closed issue.
closed :: Trigger -> Decision
closed = refuse CodeClosed "The issue is closed. The grantee can start a review only on an open issue." . refusedReaction

-- | Someone who is neither a grantee, a listed reviewer nor the champion
-- asked for a run, or edited the grantee set's report: what they did, and
-- their login.
notEligible :: Text -> Text -> Decision
notEligible what by =
  refuse CodeNotEligible (what <> " by `" <> by <> "`, who is neither the grantee nor a " <> reviewerOrChampion <> ", starts nothing.") Nothing

-- | A text that is not a delivery report.
notReport :: Decision
notReport = refuse CodeNotReport "The text is not a delivery report." Nothing

-- | An edit that changed nothing the review reads.
nothingChanged :: Decision
nothingChanged = refuse CodeNoChange "The edit changed nothing the review reads." Nothing
