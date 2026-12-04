-- | Gate 2: the GitVote vote on the milestone issue, its decision and reads.
--
-- The vote app (@git-vote[bot]@) posts a @## Vote created@ comment when a
-- vote opens and a @## Vote closed@ or @## Vote cancelled@ one when it
-- ends, and sets the @gitvote/...@ labels. The gate reads the state of the
-- last round from those comments, and falls back to the labels when no
-- comment of the app was read. It reports the state and never infers
-- acceptance: whether an open vote is a flag is the committee's call, which
-- the level table in the gate list holds.
--
-- "Dfreview.Gates.Vote.Read" reads the comments and "Dfreview.Gates.Vote.Types"
-- holds the values; this module decides and gathers.
module Dfreview.Gates.Vote
  ( decide
  , gather
  , voteGate
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime)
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
import Dfreview.GitHub (Comment (..), GitHub, Issue (..), Pull (..), getPull)
import Dfreview.Text (day)
import Dfreview.Types.Gate (GateLink (..), GateResult (..), Level (..), unknownGate)
import Dfreview.Types.Milestone (ReportComment (..), reportTime)

-- | The level a state name names in the level table, or unknown when the
-- table does not list it.
levelFor :: Map Text Level -> VoteState -> Level
levelFor levels state = fromMaybe GateUnknown (Map.lookup (voteStateName state) levels)

-- | The gate's result on the facts it read: the state's level from the
-- level table, a flag for a disagreeing label, and the sentences that say
-- the state, who opened the vote and its terms.
decide :: VoteSettings -> VoteView -> GateResult
decide settings view =
  GateResult
    { gateId = "open-vote"
    , gateTitle = knownGateTitle "open-vote"
    , gateLevel = level
    , gateSummary = T.unwords sentences
    , gateLinks = links
    }
  where
    state = voteViewState view
    level
      | voteViewMismatch view && "labels_disagree_with_comments" `elem` voteAlsoFlag settings = GateFlag
      | otherwise = levelFor (voteLevels settings) state
    sentences = stateSentence : conditionSentences
    stateSentence = case state of
      VoteNone -> "No GitVote vote on this issue."
      VoteOpen ->
        "A vote is open on this issue, opened"
          <> maybe "" by (voteRoundOpenedBy =<< voteViewRound view)
          <> maybe "" (\at -> " on " <> day at) (voteRoundOpenedAt <$> voteViewRound view)
          <> maybe "" (\at -> ". It closes by " <> day at <> " at the latest.") (voteRoundEndsBy =<< voteViewRound view)
          <> maybe "" (\d -> " Terms: the vote will be open for " <> d <> ".") (voteRoundDuration =<< voteViewRound view)
          <> maybe "" (\s -> " It will pass if at least " <> s <> " of the binding votes are in favor.") (voteRoundThreshold =<< voteViewRound view)
          <> "."
      VotePassed ->
        "The last vote on this issue passed"
          <> maybe "" (\at -> " on " <> day at) (voteViewClosedAt view)
          <> maybe "" (\pct -> " (" <> pct <> " in favor).") (voteViewInFavor view)
      VoteFailed ->
        "The last vote on this issue did not pass"
          <> maybe "" (\at -> " on " <> day at) (voteViewClosedAt view)
          <> maybe "" (\pct -> " (" <> pct <> " in favor).") (voteViewInFavor view)
      VoteClosed ->
        "The last vote on this issue closed"
          <> maybe "" (\at -> " on " <> day at) (voteViewClosedAt view)
          <> "; the bot could not read its result."
      VoteCancelled ->
        "The last vote on this issue was cancelled"
          <> maybe "" (\at -> " on " <> day at) (voteViewCancelledAt view)
          <> "."
    by who = " by " <> who
    conditionSentences =
      [ "The gitvote labels say " <> voteStateName (voteViewFromLabels view)
          <> "; the vote comments say "
          <> voteStateName (fromMaybe VoteNone (voteViewFromComments view))
          <> "."
      | voteViewMismatch view
      ]
    links =
      maybe [] (\url -> [GateLink url "vote result"]) (voteViewClosedUrl view)
        <> maybe [] (\url -> [GateLink url "vote cancellation"]) (voteViewCancelledUrl view)
        <> maybe [] (\r -> [GateLink url "vote comment" | Just url <- [voteRoundUrl r]]) (voteViewRound view)

-- | Gather the facts: the issue's labels and comments are given, the
-- proposal PR is read once.
gather :: GitHub -> Issue -> [Comment] -> [ReportComment] -> Maybe Int -> IO VoteFacts
gather gh issue comments reports proposalPr = do
  pr <- case proposalPr of
    Nothing -> pure Nothing
    Just n -> do
      answer <- getPull gh "canton-foundation/canton-dev-fund" n
      pure (either (const Nothing) Just answer)
  pure
    VoteFacts
      { voteFactsLabels = issueLabels issue
      , voteFactsComments = Just comments
      , voteFactsProposalPr = (\p -> (pullUrl p, pullLabels p)) <$> pr
      , voteFactsLatestReport = latestReportTime reports
      , voteFactsChampion = Nothing
      }

-- | The gate: the settings, then the pure decision over the gathered facts.
voteGate :: GateEntry -> VoteFacts -> IO GateResult
voteGate entry facts = do
  settings <- compileVoteSettings entry
  pure $ case settings of
    Left why -> unknownGate (gateEntryId entry) (gateTitleOf entry) ("its settings in the gate list are not valid: " <> why)
    Right ok -> decide ok (readVote ok (voteFactsLabels facts) (voteFactsComments facts))
  where
    gateTitleOf e = fromMaybe (knownGateTitle (gateEntryId e)) (gateEntryTitle e)

-- | The latest delivery report's time, for the vote's own condition.
latestReportTime :: [ReportComment] -> Maybe UTCTime
latestReportTime [] = Nothing
latestReportTime reports = Just (maximum (map reportTime reports))
