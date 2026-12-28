-- | Whether an event of the Fund's repository starts a review, and with
-- what charge, force and reaction.
--
-- This is the decision alone, as pure functions: the caller
-- ('Dfreview.Job.Route', 'Dfreview.Job.Start') reads GitHub, resolves who
-- is who, and hands the facts in as a 'Who'. The same rules decide an
-- event twice: once when it arrives ('decide'), and again at the start of
-- the run the decision dispatched, which does not trust its dispatch
-- ('redecide').
--
-- The event and the decision's shapes are in "Dfreview.Trigger.Event" and
-- "Dfreview.Trigger.Decision"; the commands and the status line have their
-- own modules.
module Dfreview.Trigger
  ( -- * The event
    Sender (..)
  , Edit (..)
  , Event (..)
  , senderOf

    -- * The facts of one issue
  , Who (..)
  , whoByBot
  , whoStartable
  , chargedToday

    -- * The decision
  , Code (..)
  , Reaction (..)
  , reactionWord
  , Mark (..)
  , Decision (..)
  , StartRequest (..)
  , Refusal (..)
  , decide
  , dailyDecision
  , redecide
  , refusedReaction

    -- * The commands' first lines
  , isMarkLine
  , markLine
  , isVerifyLine
  , verifyNamed

    -- * The status line
  , statusLine
  , withStatusLine
  , statusLineOf
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Trigger.Commands (isMarkLine, markLine)
import Dfreview.Trigger.Decision
import Dfreview.Trigger.Event
import Dfreview.Trigger.Facts (Who (..), chargedToday, whoStartable)
import Dfreview.Trigger.Status (statusLine, statusLineOf, withStatusLine)
import Dfreview.Trigger.Verify (isVerifyLine, verifyNamed)
import Dfreview.Types.Run (Mode (..), Trigger (..))
import Dfreview.Types.State (BotState (..), RunEntry (..))

-- | Whether an event is from a bot account: the payload says so, the login
-- ends in @[bot]@, or it is the bot's own.
whoByBot :: Who -> Sender -> Bool
whoByBot who sender =
  senderBot sender
    || "[bot]" `T.isSuffixOf` T.toLower (senderLogin sender)
    || T.toLower (senderLogin sender) == T.toLower (whoBotLogin who)

-- The event matrix --------------------------------------------------------

-- | Decide one event, by the matrix of the review's design:
--
--  * an event from a bot account starts nothing;
--  * a comment whose first line is @/wrong \<id\> [reason]@ is a mark;
--  * a comment whose first line is @/verify [@login...]@ is a start
--    request, and so is the start label;
--  * a comment or issue body that reads as a delivery report starts a run
--    when the grantee set posts it, or when the grantee set or a listed
--    reviewer edits a comment or issue body that the grantee set wrote
--    ('reportEdit');
--  * a manual dispatch starts a run for whoever dispatched it;
--  * the daily pass is 'dailyDecision'.
decide :: Who -> Event -> Decision
decide who event
  | Just sender <- senderOf event
  , whoByBot who sender =
      refuse CodeBot ("Events from bot accounts start nothing (`" <> senderLogin sender <> "`).") Nothing
  | otherwise = case event of
      CommentCreated _ cid body author
        | Just mark <- markLine who (senderLogin author) body -> Marked mark
        | Just named <- verifyNamed body -> startRequest who ByCommand (senderLogin author) (Just cid) named
        | otherwise -> ifReport True (whoCouldBeReport who body) (reportChange who ByReport (senderLogin author) (Just cid))
      CommentEdited _ cid edit -> ifReportEdit (whoCouldBeReport who) edit (Just cid)
      IssueOpened _ body author ->
        ifReport True (whoBodyCouldBeReport who body) (reportChange who ByReport (senderLogin author) Nothing)
      IssueEdited _ edit -> ifReportEdit (whoBodyCouldBeReport who) edit Nothing
      IssueLabeled _ by label
        | T.toLower label /= T.toLower (whoStartLabel who) ->
            refuse CodeIgnored "Only the start label starts a review." Nothing
        | otherwise -> startRequest who ByLabel by Nothing []
      Daily -> dailyDecision who (whoReportHash who)
      ManualDispatch _ actor mode commentId -> manualDispatch who actor mode commentId
  where
    -- A comment or an issue body is decided as a report only on a milestone
    -- issue, when it is new or an edit changed it, and when it reads as one.
    ifReport changed isReport decision
      | not (whoMilestone who) = notMilestone
      | not changed = nothingChanged
      | not isReport = notReport
      | otherwise = decision
    -- An edit is decided by who made it and who wrote the text.
    ifReportEdit couldBeReport edit commentId =
      ifReport (editChanged edit) (couldBeReport (editBody edit)) (reportEdit who (senderLogin (editBy edit)) (editAuthor edit) commentId)

-- The start's own decision ------------------------------------------------

-- | Decide the run a dispatch admits again, by the rule its trigger had,
-- and not as a manual run: a command is the comment the dispatch names
-- (which must read @/verify@), a label is the label by the actor, a report
-- is a report change by the actor, the daily pass is 'dailyDecision', and a
-- manual dispatch is the manual rule. A measurement is always a forced,
-- uncharged start, whatever its trigger.
redecide :: Who -> Trigger -> Maybe Text -> Maybe (Int, Text) -> Mode -> Decision
redecide who trigger actor comment mode
  | mode == Measure = Start (measurement trigger actor comment)
  | otherwise = case trigger of
      ByCommand -> case (actor, comment) of
        (Just by, Just (cid, body))
          | Just named <- verifyNamed body -> startRequest who ByCommand by (Just cid) named
        _ -> refuse CodeIgnored "The run names no `/verify` comment of its starter." Nothing
      ByLabel -> withActor actor $ \by -> startRequest who ByLabel by Nothing []
      ByReport -> reportRedecide who ByReport actor comment
      ByReportEdit -> reportRedecide who ByReportEdit actor comment
      ByDaily -> dailyDecision who (whoReportHash who)
      ByManual -> manualDispatch who actor mode (fst <$> comment)

-- | Decide a label or a report by the actor the start names, or refuse it
-- when the start names none.
withActor :: Maybe Text -> (Text -> Decision) -> Decision
withActor actor decideBy = maybe (refuse CodeIgnored "The run names no starter." Nothing) decideBy actor

-- | A report change the start decides again. The start passes the comment
-- the dispatch names only when the run's actor wrote it: it must then read
-- as a report, and an edit of it is decided as the route decides an edit by
-- its author. With none passed, the report is the issue body or a comment
-- that the actor edited but did not write, and the decision rests on the
-- actor alone. A run that waited for another starts nothing when that one
-- read the change too, unless its run was given back.
reportRedecide :: Who -> Trigger -> Maybe Text -> Maybe (Int, Text) -> Decision
reportRedecide who trigger actor comment
  | reviewed who (whoReportHash who) && not givenBack =
      refuse CodeUnchanged "The posted review has read the delivery report as it stands now, so no new one was started." Nothing
  | otherwise = withActor actor $ \by -> case comment of
      Nothing -> reportChange who trigger by Nothing
      Just (cid, body)
        | not (whoCouldBeReport who body) -> notReport
        | trigger == ByReportEdit -> reportEdit who by by (Just cid)
        | otherwise -> reportChange who trigger by (Just cid)
  where
    state = whoState who
    givenBack = or [entryRefunded entry | entry <- stateRuns state, Just (entryRun entry) == stateLastRun state]

-- | A measurement: forced and uncharged whoever dispatched it, and of no
-- trigger's rule.
measurement :: Trigger -> Maybe Text -> Maybe (Int, Text) -> StartRequest
measurement trigger actor comment =
  StartRequest
    { requestTrigger = trigger
    , requestStarter = actor
    , requestCharged = False
    , requestForce = True
    , requestCommentId = fst <$> comment
    , requestLink = []
    , requestReaction = Nothing
    , requestMode = Measure
    , requestReason = "Measurement run" <> maybe "" (\name -> " by `" <> name <> "`") actor
    }

-- The daily pass ----------------------------------------------------------

-- | The daily pass's decision for one issue. It reviews the report when the
-- hash of what the posted review read differs from the report as the issue
-- stands now, or when no review was posted yet; an unchanged report is
-- skipped, with a closed or non-milestone issue and an issue without a
-- report of the grantee set.
dailyDecision :: Who -> Text -> Decision
dailyDecision who hash
  | not (whoMilestone who) = notMilestone
  | not (whoOpen who) = refuse CodeClosed "The daily pass skips closed issues." Nothing
  | not (whoReported who) = refuse CodeNoReport "Daily pass: no delivery report on this issue." Nothing
  | reviewed who hash = refuse CodeUnchanged "Daily pass: nothing changed since the review the comment shows." Nothing
  | otherwise =
      admit
        who
        StartRequest
          { requestTrigger = ByDaily
          , requestStarter = Nothing
          , requestCharged = False
          , requestForce = False
          , requestCommentId = Nothing
          , requestLink = []
          , requestReaction = Nothing
          , requestMode = Review
          , requestReason = case stateReportHash (whoState who) of
              Nothing -> "Daily pass: no posted review has read the delivery report."
              Just _ -> "Daily pass: the delivery report changed."
          }

-- | Whether the posted review read the delivery report with this hash.
reviewed :: Who -> Text -> Bool
reviewed who hash = stateReportHash (whoState who) == Just hash
