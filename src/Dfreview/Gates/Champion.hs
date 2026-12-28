-- | The gate that asks whether the grant's champion has looked at the
-- delivery.
--
-- The Fund keeps no record called "endorsement", so the gate reads two
-- signs. The stronger one is that a champion moved the milestone into the
-- board column for endorsed milestones, or into a later column. The weaker
-- one is that a champion commented after the delivery report was posted or
-- last edited, with more than a command such as @/verify@. The gate does not
-- judge what such a comment says.
--
-- The gate passes on either sign. It raises a flag when someone else moved
-- the milestone into an endorsed column and no champion has commented, and
-- when there is a report but no sign at all. It answers "unknown" when no
-- champion is known, and when there is neither a sign nor a report.
module Dfreview.Gates.Champion
  ( ChampionSettings (..)
  , ChampionFacts (..)
  , decide
  , entryMove
  , stayMoves
  , championSettings
  , commentSigns
  , onlyCommand
  , championGate
  ) where

import Data.List (find)
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime)
import Dfreview.Board (BoardRead, BoardView (..), StatusChange (..))
import Dfreview.Champion (isChampion)
import Dfreview.Gates.Config (GateEntry (..), entryKeys, knownGateTitle, textAt, textListAt)
import Dfreview.GitHub (Comment (..), isBotLogin)
import Dfreview.Text (day, sentenceList)
import Dfreview.Types.Gate (GateLink (..), GateResult (..), Level (..), unknownGate)

-- | The gate's settings, from its entry in the gate list.
data ChampionSettings = ChampionSettings
  { champEndorsedStatus :: Text
  -- ^ The board column whose description says the champion reviewed the evidence.
  , champLaterStatuses :: [Text]
  -- ^ Columns after it: a milestone there has passed it.
  }
  deriving (Eq, Show)

-- | What the gate read. The pure 'decide' works only on this.
data ChampionFacts = ChampionFacts
  { champChampions :: [Text]
  -- ^ The champion logins the start job found.
  , champBoard :: BoardRead
  -- ^ The board, or why it could not be read.
  , champLatestReport :: Maybe UTCTime
  -- ^ When the delivery report was posted or last edited.
  , champComments :: [(Text, UTCTime)]
  -- ^ Every comment of the issue that is more than a command: by whom, when.
  , champGrantees :: Maybe [Text]
  -- ^ The grantee set, so that a champion in it is said; 'Nothing' when
  -- none was given.
  }
  deriving (Eq, Show)

-- | The gate's settings, read from its entry in the gate list. Both have
-- defaults, so the committee may leave the usual column names out.
championSettings :: GateEntry -> Either Text ChampionSettings
championSettings entry = do
  keys <- entryKeys (gateEntrySettings entry)
  endorsed <- textAt "endorsed_status" keys
  later <- textListAt "later_statuses" keys
  pure
    ChampionSettings
      { champEndorsedStatus = fromMaybe "Ready for Vote" endorsed
      , champLaterStatuses = fromMaybe ["Milestone Approved", "Payment under way", "Done"] later
      }

-- | The comments that can be a champion's sign of review, by whom and when:
-- every comment by a person that is more than a command.
commentSigns :: [Comment] -> [(Text, UTCTime)]
commentSigns comments =
  [ (commentAuthor comment, commentCreatedAt comment)
  | comment <- comments
  , not (isBotLogin (commentAuthor comment))
  , not (onlyCommand (commentBody comment))
  ]

-- | Whether a comment is only a command, such as @/vote@ or
-- @/verify \@login@: a word that starts with a slash, and after it nothing
-- but logins. A @/wrong@ mark says more, since it names a line of the bot's
-- report.
onlyCommand :: Text -> Bool
onlyCommand body = case T.words body of
  command : names -> "/" `T.isPrefixOf` command && all ("@" `T.isPrefixOf`) names
  [] -> False

-- | The gate's result for the facts, under the title the gate list gives
-- it. Settings that cannot be read make the gate unknown.
championGate :: GateEntry -> ChampionFacts -> GateResult
championGate entry facts = case championSettings entry of
  Left why -> unknownGate (gateEntryId entry) title ("its settings in the gate list are not valid: " <> why)
  Right settings -> (decide settings facts){gateTitle = title}
  where
    title = fromMaybe (knownGateTitle (gateEntryId entry)) (gateEntryTitle entry)

-- | The moves of the milestone's current stay in the given columns, oldest
-- first: the latest move into one of them and every later move that stayed in
-- them, such as from "Ready for Vote" to "Milestone Approved". Empty when the
-- latest move did not go into one of the columns. The board gives its moves
-- newest first.
stayMoves :: [Text] -> [StatusChange] -> [StatusChange]
stayMoves columns = reverse . takeWhile ((`elem` columns) . statusChangeTo)

-- | The move that began the milestone's current stay in the given columns:
-- the oldest move of 'stayMoves'. 'Nothing' when the latest move did not go
-- into one of the columns.
entryMove :: [Text] -> [StatusChange] -> Maybe StatusChange
entryMove columns = listToMaybe . stayMoves columns

-- | The gate's decision. The first rule that applies decides:
--
--   1. No champion is known: unknown.
--   2. A champion moved the milestone into an endorsed column, or on from it:
--      pass.
--   3. A champion commented after the delivery report's last change: pass.
--   4. The milestone is in an endorsed column, but not through a
--      champion's move: flag.
--   5. There is no delivery report to compare comments with: unknown.
--   6. Otherwise there is no sign of the champion: flag.
decide :: ChampionSettings -> ChampionFacts -> GateResult
decide settings facts
  | null champions = answer GateUnknown "The bot could not tell which account is the champion's." []
  | Just move <- championMove
  , Just mover <- statusChangeBy move =
      answer
        GatePass
        (mover <> ", the champion, moved this milestone to " <> statusChangeTo move <> " on " <> day (statusChangeAt move) <> "." <> alsoGrantee mover)
        [boardLink]
  | (who, at) : _ <- commentsAfterReport =
      answer
        GatePass
        ( who
            <> ", the champion, commented on "
            <> day at
            <> ", after the delivery report's last change on "
            <> maybe "" day (champLatestReport facts)
            <> ". The bot does not judge what the comment says."
            <> alsoGrantee who
        )
        []
  | Just status <- endorsedStatus = answer GateFlag (movedByOther status) [boardLink]
  | otherwise = case champLatestReport facts of
      Nothing ->
        answer
          GateUnknown
          ("No delivery report was found, so the bot cannot compare the champion's comments with it. " <> boardSays)
          []
      Just reportAt ->
        answer
          GateFlag
          ( "No sign that the champion ("
              <> sentenceList champions
              <> ") reviewed the delivery report since its last change on "
              <> day reportAt
              <> "."
              <> maybe "" (\why -> " The bot could not read the board, so it checked comments only: " <> why <> ".") boardUnread
          )
          [boardLink | isNothing boardUnread]
  where
    champions = champChampions facts
    endorsedColumns = champEndorsedStatus settings : champLaterStatuses settings

    -- The board, when it could be read; otherwise why it could not.
    readableBoard = either (const Nothing) Just (champBoard facts)
    boardUnread = either Just (const Nothing) (champBoard facts)

    -- The endorsed column the milestone is in now, and the move that
    -- brought it into the endorsed columns.
    endorsedStatus = case readableBoard >>= viewCurrentStatus of
      Just status | status `elem` endorsedColumns -> Just status
      _ -> Nothing
    entry = endorsedStatus >> readableBoard >>= entryMove endorsedColumns . viewStatusChanges

    -- The first move of the stay that a champion made. Someone else may have
    -- moved the milestone into the endorsed column, and a champion who moved
    -- it on from there has endorsed it just the same: the columns after the
    -- endorsed one say the milestone is past the champion's review.
    championMove =
      endorsedStatus
        >> readableBoard
        >>= find (\move -> maybe False (isChampion champions) (statusChangeBy move)) . stayMoves endorsedColumns . viewStatusChanges

    commentsAfterReport = case champLatestReport facts of
      Nothing -> []
      Just reportAt -> [(who, at) | (who, at) <- champComments facts, isChampion champions who, at > reportAt]

    movedByOther status = case entry of
      Just move ->
        "The board shows "
          <> status
          <> ". "
          <> fromMaybe "Someone the bot cannot name" (statusChangeBy move)
          <> " moved the milestone to "
          <> statusChangeTo move
          <> " on "
          <> day (statusChangeAt move)
          <> championIs
      Nothing ->
        "The board shows " <> status <> ", and the bot found no record of who set it" <> championIs
    championIs = ". The champion is " <> sentenceList champions <> "." <> noComment
    noComment = case champLatestReport facts of
      Just _ -> " No champion has commented on the delivery since the report's last change."
      Nothing -> ""

    boardSays = case (boardUnread, readableBoard >>= viewCurrentStatus) of
      (Just why, _) -> "The board could not be read: " <> why <> "."
      (Nothing, Just status) -> "The board shows " <> status <> "."
      (Nothing, Nothing) -> "The milestone has no status on the board."

    alsoGrantee who = case champGrantees facts of
      Just grantees | T.toLower who `elem` map T.toLower grantees -> " " <> who <> " is also in the grantee set."
      _ -> ""

    -- the board has no address a reader can open, so the link names it only
    boardLink = GateLink{gateLinkUrl = "", gateLinkLabel = "board"}
    answer level summary links =
      GateResult
        { gateId = "champion-endorsement"
        , gateTitle = knownGateTitle "champion-endorsement"
        , gateLevel = level
        , gateSummary = summary
        , gateLinks = links
        }
