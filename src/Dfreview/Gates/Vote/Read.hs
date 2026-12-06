-- | Reading the vote app's comments and deciding what state they show.
--
-- The vote app posts one comment to open a round, status comments while it
-- runs, and a closing or cancelling comment. This module picks those
-- comments out, reads the state they and the labels show, and reads the
-- last round's terms. It is pure: the comments are given.
module Dfreview.Gates.Vote.Read
  ( readVoteComments
  , labelState
  , readVote
  ) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime, addUTCTime)
import Dfreview.Gates.Vote.Types (VoteRound (..), VoteSettings (..), VoteState (..), VoteView (..))
import Dfreview.GitHub (Comment (..))
import Dfreview.Regex (Regex, namedCaptures)
import Text.Read (readMaybe)

-- | One comment of the vote app, with which kind of comment it is.
data VoteComment = VoteComment
  { vcKind :: Text
  -- ^ @created@, @status@, @closed@ or @cancelled@.
  , vcAt :: UTCTime
  , vcUrl :: Maybe Text
  , vcBody :: Text
  }
  deriving (Eq, Show)

-- | The vote app's comments, oldest first. A comment counts when its first
-- line begins with one of the headings in the settings.
readVoteComments :: VoteSettings -> [Comment] -> [VoteComment]
readVoteComments settings comments =
  sortOn
    vcAt
    [ VoteComment
        { vcKind = kind
        , vcAt = commentCreatedAt c
        , vcUrl = Just (commentUrl c)
        , vcBody = commentBody c
        }
    | c <- comments
    , commentAuthor c == voteApp settings
    , kind <- mapMaybe (headingOf (commentBody c)) (Map.toList (voteHeadings settings))
    ]
  where
    headingOf body (kind, heading) =
      if heading `T.isPrefixOf` T.stripStart (headLine body) then Just kind else Nothing
    headLine = T.takeWhile (/= '\n') . T.stripStart

-- | The state the labels show: the most specific label that is set.
labelState :: Map Text Text -> [Text] -> VoteState
labelState labels on
  | labelSet "open" = VoteOpen
  | labelSet "passed" = VotePassed
  | labelSet "failed" = VoteFailed
  | labelSet "closed" = VoteClosed
  | labelSet "any" = VoteCancelled
  | otherwise = VoteNone
  where
    labelSet name = any ((== labelName name) . T.toLower) on
    labelName name = T.toLower (Map.findWithDefault "" name labels)

-- | The share in favor the latest status or closing comment states.
inFavorOf :: [Regex] -> Text -> Maybe Text
inFavorOf patterns body = listToMaybe (mapMaybe (`share` body) patterns)
  where
    share pattern text = (<> "%") . Map.findWithDefault "" "pct" <$> namedCaptures pattern text

-- | The vote on one issue, from its labels and the vote app's comments.
readVote :: VoteSettings -> [Text] -> Maybe [Comment] -> VoteView
readVote settings labels comments = view
  where
    fromLabels = labelState (voteLabels settings) labels
    voteComments = maybe [] (readVoteComments settings) comments
    decisive = listToMaybe (reverse [c | c <- voteComments, vcKind c /= "status"])
    fromComments =
      case comments of
        Nothing -> Nothing
        Just _ ->
          Just $ case decisive of
            Nothing -> VoteNone
            Just last'
              | vcKind last' == "created" -> VoteOpen
              | vcKind last' == "cancelled" -> VoteCancelled
              | voteResultWord "passed" `T.isInfixOf` vcBody last' -> VotePassed
              | voteResultWord "failed" `T.isInfixOf` vcBody last' -> VoteFailed
              | otherwise -> VoteClosed
    voteResultWord name = Map.findWithDefault "" name (voteResults settings)
    created = [c | c <- voteComments, vcKind c == "created"]
    lastCreated = listToMaybe (reverse created)
    latestRound = lastCreated >>= roundOf
    roundOf c =
      let caps = fromMaybe Map.empty (namedCaptures (voteTerms settings) (vcBody c))
          opener = fromMaybe Map.empty (namedCaptures (voteOpener settings) (vcBody c))
       in Just
            VoteRound
              { voteRoundOpenedAt = vcAt c
              , voteRoundOpenedBy = Map.lookup "login" opener
              , voteRoundUrl = vcUrl c
              , voteRoundDuration = Map.lookup "duration" caps
              , voteRoundThreshold = (<> "%") <$> Map.lookup "threshold" caps
              , voteRoundEndsBy = (\seconds -> addUTCTime (fromIntegral seconds) (vcAt c)) <$> (Map.lookup "duration" caps >>= durationSeconds)
              }
    thisRound = case lastCreated of
      Nothing -> []
      Just last' -> [c | c <- voteComments, vcAt c >= vcAt last']
    tallied = listToMaybe (reverse [c | c <- thisRound, vcKind c == "status" || vcKind c == "closed"])
    closed = case decisive of
      Just c | vcKind c == "closed" -> Just c
      _ -> Nothing
    cancelled = case decisive of
      Just c | vcKind c == "cancelled" -> Just c
      _ -> Nothing
    view =
      VoteView
        { voteViewState = fromMaybe fromLabels fromComments
        , voteViewFromLabels = fromLabels
        , voteViewFromComments = fromComments
        , voteViewMismatch = maybe False (/= fromLabels) fromComments
        , voteViewRounds = length created
        , voteViewRound = latestRound
        , voteViewClosedAt = vcAt <$> closed
        , voteViewClosedUrl = vcUrl =<< closed
        , voteViewCancelledAt = vcAt <$> cancelled
        , voteViewCancelledUrl = vcUrl =<< cancelled
        , voteViewInFavor = inFavorOf (voteInFavor settings) . vcBody =<< tallied
        }

-- | "21days", "7d", "1week 2days": how many seconds the vote runs. A part
-- that is not a number followed by a known unit gives nothing.
durationSeconds :: Text -> Maybe Int
durationSeconds text = sum <$> mapM parse (T.words (T.toLower text))
  where
    parse part = case T.span (\c -> c >= '0' && c <= '9') part of
      (digits, unitName)
        | not (T.null digits)
        , Just seconds <- Map.lookup (T.toLower unitName) units ->
            (* seconds) <$> readMaybe (T.unpack digits)
      _ -> Nothing
    units =
      Map.fromList
        [ ("m", 60)
        , ("min", 60)
        , ("mins", 60)
        , ("minute", 60)
        , ("minutes", 60)
        , ("h", 3600)
        , ("hour", 3600)
        , ("hours", 3600)
        , ("d", 86400)
        , ("day", 86400)
        , ("days", 86400)
        , ("w", 604800)
        , ("week", 604800)
        , ("weeks", 604800)
        ]
