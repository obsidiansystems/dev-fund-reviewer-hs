-- | Gate 1: the champion's endorsement of the delivery.
--
-- Nothing in the Fund's records is the champion's endorsement; the two
-- signs the gate reads are the champion's move of the milestone into the
-- endorsed board column (or a later one), and a comment by a champion after
-- the latest delivery report. The gate never judges what a comment says:
-- only a move on the board is called an endorsement. A move someone else
-- made, and no sign at all, flag the review; no champion, no board access,
-- and no report to compare with, leave the gate unknown. The pure decision
-- is 'decide'; the reads are gathered into 'ChampionFacts' by the thin
-- 'gather'.
module Dfreview.Gates.Champion
  ( ChampionSettings (..)
  , ChampionFacts (..)
  , ChampionOutcome (..)
  , decide
  , compileChampionSettings
  , gather
  , championGate
  ) where

import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (Root, loadBoardConfig)
import Dfreview.Gates.Board (BoardMove (..), BoardRead (..), readBoard)
import Dfreview.Gates.Config (GateEntry (..), entryKeys, knownGateTitle, textAt, textListAt)
import Dfreview.GitHub (Comment (..), GitHub, Issue (..), isBotLogin)
import Dfreview.Text (day, sentenceList)
import Dfreview.Types.Gate (GateLink (..), GateResult (..), Level (..), unknownGate)
import Dfreview.Types.Milestone (ReportComment (..), reportTime)
import Data.Time.Clock (UTCTime)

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
  , champBoard :: Maybe BoardRead
  -- ^ 'Nothing' when the board was not read at all.
  , champLatestReport :: Maybe UTCTime
  -- ^ When the delivery report was posted or last edited.
  , champComments :: [(Text, UTCTime)]
  -- ^ Every comment of the issue: by whom, when.
  , champGrantees :: Maybe [Text]
  -- ^ The grantee set, so that a champion in it is said; 'Nothing' when
  -- none was given.
  }
  deriving (Eq, Show)

-- | The gate's decision before it is put in words.
data ChampionOutcome = ChampionOutcome
  { championLevel :: Level
  , championSentences :: [Text]
  , championEndorsedAt :: Maybe UTCTime
  , championEndorser :: Maybe Text
  }
  deriving (Eq, Show)

-- | Read the gate's settings from its entry. The endorsed status has a
-- default, so that the committee may leave the common columns out.
compileChampionSettings :: GateEntry -> IO (Either Text ChampionSettings)
compileChampionSettings entry = pure $ do
  keys <- entryKeys (gateEntrySettings entry)
  endorsed <- textAt "endorsed_status" keys
  later <- textListAt "later_statuses" keys
  pure
    ChampionSettings
      { champEndorsedStatus = fromMaybe "Ready for Vote" endorsed
      , champLaterStatuses = fromMaybe ["Milestone Approved", "Payment under way", "Done"] later
      }

-- | The time the delivery report last said what it says now.
latestReportTime :: [ReportComment] -> Maybe UTCTime
latestReportTime [] = Nothing
latestReportTime reports = Just (maximum (map reportTime reports))

-- | Gather what the gate reads: the board, and the comments of the issue.
gather :: GitHub -> Root -> Issue -> [Comment] -> [ReportComment] -> [Text] -> Maybe [Text] -> IO ChampionFacts
gather gh root issue comments reports champions grantees = do
  boardConfig <- loadBoardConfig root
  board <- readBoard gh boardConfig (issueNumber issue)
  pure
    ChampionFacts
      { champChampions = champions
      , champBoard = Just board
      , champLatestReport = latestReportTime reports
      , champComments = [(commentAuthor c, commentCreatedAt c) | c <- comments, not (isBotLogin (commentAuthor c))]
      , champGrantees = grantees
      }

-- | The gate: the reads, then the pure decision, put in words.
championGate :: GateEntry -> ChampionFacts -> IO GateResult
championGate entry facts = do
  settings <- compileChampionSettings entry
  pure $ case settings of
    Left why -> unknownGate (gateEntryId entry) title ("its settings in the gate list are not valid: " <> why)
    Right ok -> decide ok facts
  where
    title = maybe (knownGateTitle (gateEntryId entry)) id (gateEntryTitle entry)

-- The pure decision ------------------------------------------------------

-- | The gate's decision on the facts, with its links. The first rule that
-- decides wins:
--
--   * no champion is known: unknown;
--   * a champion moved the milestone into the endorsed column, or a later
--     one: pass;
--   * a champion commented after the latest delivery report: pass, without
--     judging the comment;
--   * the board shows the endorsed status or a later one, set by someone
--     else, and no champion commented after the report: flag;
--   * no delivery report to compare a comment with, and no board move:
--     unknown;
--   * otherwise: no sign of the champion, which flags.
decide :: ChampionSettings -> ChampionFacts -> GateResult
decide settings facts
  | null (champChampions facts) =
      answer GateUnknown ["The bot could not tell who the champion is: no source names one."] []
  | Just status <- statusNow
  , status `elem` range =
      -- The board column is the first sign: a champion's move into it, or a
      -- flag when someone else made it.
      case setterMove of
        Just move | isChampion (fromMaybe "" (boardMoveBy move)) -> passedByBoard move
        Just move ->
          answer
            GateFlag
            [ "The board shows " <> status <> ", set by " <> fromMaybe "someone the bot cannot name" (boardMoveBy move)
                <> " on "
                <> day (boardMoveAt move)
                <> ", who is not the champion ("
                <> sentenceList (champChampions facts)
                <> ")."
                <> note "The champion has not commented since the report."
            ]
            [boardLink]
        Nothing ->
          answer
            GateFlag
            [ "The board shows " <> status <> " and the bot found no record of who set it; the champion is "
                <> sentenceList (champChampions facts)
                <> "."
            ]
            [boardLink]
  | (at : _) <- commentsAfterReport = passedByComment at
  | endorsedWithoutMove =
      answer
        GateFlag
        ["The board shows " <> fromMaybe "an endorsed status" statusNow <> ", and no champion commented since the report."]
        [boardLink]
  | otherwise =
      case champLatestReport facts of
        Nothing -> noReport
        Just reportAt
          | boardUnread ->
              noSign reportAt (". The bot could not read the board, so it checked comments only: " <> fromMaybe "" (board >>= boardProblem)) []
          | otherwise -> noSign reportAt "" [boardLink]
  where
    range = champEndorsedStatus settings : champLaterStatuses settings

    board = champBoard facts
    boardUnread = maybe True (not . boardReadable) board
    statusNow = do
      b <- board
      if boardReadable b then boardStatus b else Nothing
    endorsedWithoutMove = maybe False (`elem` range) statusNow

    -- The move into the endorsed column that the current Status comes from:
    -- the first move of the milestone's current stay in the endorsed columns.
    setterMove =
      case board of
        Just b
          | boardReadable b ->
              listToMaybe (dropWhile (not . (`elem` range) . boardMoveTo) (reverse (boardMoves b)))
        _ -> Nothing

    isChampion who = T.toLower who `elem` map T.toLower (champChampions facts)
    commentsAfterReport = case champLatestReport facts of
      Nothing -> []
      Just reportAt -> [at | (who, at) <- champComments facts, isChampion who, at > reportAt]

    passedByBoard move =
      answer
        GatePass
        [ fromMaybe "The champion" (boardMoveBy move)
            <> ", the champion, moved this milestone to "
            <> boardMoveTo move
            <> " on "
            <> day (boardMoveAt move)
            <> "."
            <> granteeNote (boardMoveBy move)
        ]
        [boardLink]
    passedByComment at =
      answer
        GatePass
        [ "The champion commented on " <> day at <> ", after the delivery report of "
            <> day (fromMaybe at (champLatestReport facts))
            <> ". The bot does not judge what the comment says."
            <> granteeNote Nothing
        ]
        []

    note sentence = " " <> sentence
    boardLink = GateLink "" "board"
    noReport =
      answer
        GateUnknown
        [ "No delivery report was found, so the bot cannot compare the champion's comments with it. The board"
            <> boardSaid
            <> maybe "" (\why -> ": " <> why) (board >>= boardProblem)
            <> "."
        ]
        []
    noSign reportAt rest links =
      answer
        GateFlag
        [ "No sign that the champion ("
            <> sentenceList (champChampions facts)
            <> ") reviewed the delivery report of "
            <> day reportAt
            <> "."
            <> rest
        ]
        links
    boardSaid = case statusNow of
      Just status -> " shows " <> status
      Nothing -> " was not read"
    granteeNote endorser = case (champGrantees facts, endorser) of
      (Just grantees, Just who)
        | T.toLower who `elem` map T.toLower grantees -> " " <> who <> " is also in the grantee set."
      _ -> ""

    answer level sentences links =
      GateResult
        { gateId = "champion-endorsement"
        , gateTitle = knownGateTitle "champion-endorsement"
        , gateLevel = level
        , gateSummary = T.unwords sentences
        , gateLinks = links
        }