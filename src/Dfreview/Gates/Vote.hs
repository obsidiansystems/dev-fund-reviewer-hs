-- | The gate that reports the state of the GitVote vote on a milestone
-- issue.
--
-- The vote app (@git-vote[bot]@) posts a comment headed @## Vote created@
-- when a vote opens and one headed @## Vote closed@ or @## Vote cancelled@
-- when it ends, and it sets @gitvote/...@ labels on the issue. The gate
-- reads the state of the last round from those comments, and from the
-- labels when the comments were not read.
--
-- The gate reports the state. It does not decide what the state means:
-- the gate list holds a table that gives each state a level, and a list of
-- extra conditions that each raise a flag. Both are the committee's to
-- edit.
--
-- "Dfreview.Gates.Vote.Read" reads the comments, and
-- "Dfreview.Gates.Vote.Types" holds the types.
module Dfreview.Gates.Vote
  ( decide
  , voteGate
  ) where

import Data.Either (partitionEithers)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Gates.Config (GateEntry (..), knownGateTitle)
import Dfreview.Gates.Vote.Read (readVote)
import Dfreview.Gates.Vote.Settings (compileVoteSettings)
import Dfreview.Gates.Vote.Types
  ( VoteFacts (..)
  , VoteRound (..)
  , VoteSettings (..)
  , VoteState (..)
  , VoteView (..)
  , voteStateName
  )
import Dfreview.Text (day, sentenceList)
import Dfreview.Types.Gate (GateLink (..), GateResult (..), Level (..), unknownGate)

-- | The gate's result for the facts it was given.
--
-- The level is the one the level table gives the vote's state, unless an
-- extra condition holds, which makes it a flag. A condition the gate list
-- names but this code does not know makes the gate unknown, and the
-- summary names it, so that a typing mistake in the gate list cannot
-- silently switch a condition off. One that could not be read makes it
-- unknown too, with the reason, unless the gate flags already.
decide :: VoteSettings -> VoteFacts -> GateResult
decide settings facts =
  GateResult
    { gateId = "open-vote"
    , gateTitle = knownGateTitle "open-vote"
    , gateLevel = level
    , gateSummary = T.unwords (stateSentences view <> held <> unread <> unknownSentence)
    , gateLinks = linksOf view
    }
  where
    view = readVote settings (voteFactsLabels facts) (voteFactsComments facts)
    (undecided, decided) = partitionEithers (map (conditionHolds settings facts view) (voteAlsoFlag settings))
    held = catMaybes decided
    unread = [sentence | NotRead sentence <- undecided]
    unknownNames = [name | NotKnown name <- undecided]
    unknownSentence =
      [ "The gate list names " <> sentenceList unknownNames <> " under also_flag, which the bot does not know."
      | not (null unknownNames)
      ]
    stateLevel = fromMaybe GateUnknown (Map.lookup (voteStateName (voteViewState view)) (voteLevels settings))
    level
      | not (null unknownNames) = GateUnknown
      | not (null held) || stateLevel == GateFlag = GateFlag
      | not (null unread) = GateUnknown
      | otherwise = stateLevel

-- | Why the bot cannot tell whether an extra condition holds.
data Undecided
  = -- | The gate list names a condition this code does not know.
    NotKnown Text
  | -- | What it asks could not be read, in a sentence that says why.
    NotRead Text

-- | Whether one extra condition of the gate list holds. 'Right' with a
-- sentence when it does, 'Right' with nothing when it does not, and 'Left'
-- when the bot cannot tell.
conditionHolds :: VoteSettings -> VoteFacts -> VoteView -> Text -> Either Undecided (Maybe Text)
conditionHolds settings facts view name = case name of
  "labels_disagree_with_comments" ->
    Right $
      if voteViewMismatch view
        then
          Just $
            "The gitvote labels say "
              <> voteStateName (voteViewFromLabels view)
              <> ", but the vote comments say "
              <> voteStateName (fromMaybe VoteNone (voteViewFromComments view))
              <> "."
        else Nothing
  "opened_before_delivery_report" ->
    Right $ case (voteViewRound view, voteFactsLatestReport facts) of
      (Just votingRound, Just reportAt)
        | voteViewState view `elem` [VoteOpen, VotePassed, VoteFailed, VoteClosed]
        , voteRoundOpenedAt votingRound < reportAt ->
            Just $
              "The vote was opened on "
                <> day (voteRoundOpenedAt votingRound)
                <> ", before the delivery report's last change on "
                <> day reportAt
                <> "."
      _ -> Nothing
  "open_on_proposal_pr" -> case voteFactsProposalLabels facts of
    Left why ->
      Left (NotRead ("The bot could not read whether a vote is open on the proposal's pull request: " <> why <> "."))
    Right labels
      | Just openLabel <- Map.lookup "open" (voteLabels settings)
      , T.toLower openLabel `elem` map T.toLower labels ->
          Right (Just "A vote is open on the proposal's pull request.")
      | otherwise -> Right Nothing
  other -> Left (NotKnown other)

-- | The sentences that say the state of the vote, with what the comments
-- gave of its dates, its terms and its result.
stateSentences :: VoteView -> [Text]
stateSentences view = case voteViewState view of
  VoteNone -> ["No GitVote vote on this issue."]
  VoteOpen ->
    catMaybes
      [ Just ("A vote is open on this issue" <> opened <> ".")
      , (\at -> "It closes by " <> day at <> " at the latest.") <$> (votingRound >>= voteRoundEndsBy)
      , terms
      ]
  VotePassed -> ["The last vote on this issue passed" <> on (voteViewClosedAt view) <> inFavor <> "."]
  VoteFailed -> ["The last vote on this issue did not pass" <> on (voteViewClosedAt view) <> inFavor <> "."]
  VoteClosed -> ["The last vote on this issue closed" <> on (voteViewClosedAt view) <> "; the bot could not read its result."]
  VoteCancelled -> ["The last vote on this issue was cancelled" <> on (voteViewCancelledAt view) <> "."]
  where
    votingRound = voteViewRound view
    on = maybe "" (\at -> " on " <> day at)
    inFavor = maybe "" (\share -> " (" <> share <> " in favor)") (voteViewInFavor view)
    opened =
      maybe "" (", opened by " <>) (votingRound >>= voteRoundOpenedBy)
        <> on (voteRoundOpenedAt <$> votingRound)
    terms = do
      current <- votingRound
      duration <- voteRoundDuration current
      threshold <- voteRoundThreshold current
      pure ("It runs for " <> duration <> " and passes if at least " <> threshold <> " of the binding votes are in favor.")

-- | The vote app's comments that the summary speaks of.
linksOf :: VoteView -> [GateLink]
linksOf view =
  catMaybes
    [ (`GateLink` "vote result") <$> voteViewClosedUrl view
    , (`GateLink` "vote cancellation") <$> voteViewCancelledUrl view
    , (`GateLink` "vote comment") <$> (voteViewRound view >>= voteRoundUrl)
    ]

-- | The gate's result under the title the gate list gives it. Settings
-- that cannot be read make the gate unknown.
voteGate :: GateEntry -> VoteFacts -> IO GateResult
voteGate entry facts = do
  settings <- compileVoteSettings entry
  pure $ case settings of
    Left why -> unknownGate (gateEntryId entry) title ("its settings in the gate list are not valid: " <> why)
    Right compiled -> (decide compiled facts){gateTitle = title}
  where
    title = fromMaybe (knownGateTitle (gateEntryId entry)) (gateEntryTitle entry)
