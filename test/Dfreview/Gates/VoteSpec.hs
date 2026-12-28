-- | Tests of the vote gate's reading of the vote comments and its decision.
module Dfreview.Gates.VoteSpec (spec) where

import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime, addUTCTime)
import Data.Time.Format (defaultTimeLocale, parseTimeOrError)
import Dfreview.Gates.Config (GateEntry (..))
import Dfreview.Gates.Vote (decide)
import Dfreview.Gates.Vote.Read (labelState, readVote, readVoteComments)
import Dfreview.Gates.Vote.Settings (compileVoteSettings)
import Dfreview.Gates.Vote.Types (VoteFacts (..), VoteRound (..), VoteSettings (..), VoteState (..), VoteView (..))
import Dfreview.GitHub (Comment (..))
import Dfreview.Types.Gate (GateResult (..), Level (..))
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldSatisfy)

spec :: Spec
spec = do
  settings <- runIO compiled
  let viewOf given = readVote settings ["gitvote"] (Just given)

  describe "readVoteComments" $ do
    it "keeps only the vote app's comments, by their heading" $ do
      let found = readVoteComments settings (comments ++ [voteAppComment 9 "someone" "hello" t0])
      length found `shouldBe` length comments

  describe "readVote" $ do
    it "reads an open round from the comments, with opener, terms and ends-by" $ do
      let view = viewOf [created, status]
      voteViewState view `shouldBe` VoteOpen
      fmap voteRoundOpenedBy (voteViewRound view) `shouldBe` Just (Just "alice")
      fmap voteRoundThreshold (voteViewRound view) `shouldBe` Just (Just "50%")
      fmap voteRoundEndsBy (voteViewRound view) `shouldBe` Just (Just (addDaysUTCTime 21 t0))

    it "reads a passed round, with the share in favor" $ do
      let view = viewOf [created, status, closedPassed]
      voteViewState view `shouldBe` VotePassed
      voteViewInFavor view `shouldBe` Just "75.00%"

    it "reads a failed round from the labels when the comments are not read" $ do
      let view = readVote settings ["gitvote", "gitvote/failed"] Nothing
      voteViewState view `shouldBe` VoteFailed

    it "reads a cancelled round" $ do
      let view = viewOf [created, cancelled]
      voteViewState view `shouldBe` VoteCancelled
      voteViewRounds view `shouldBe` 1

    it "sees the labels disagreeing with the comments" $ do
      let view = readVote settings ["gitvote", "gitvote/open"] (Just [created, closedPassed])
      -- The comments say the vote passed; the open label disagrees.
      (voteViewState view, voteViewMismatch view) `shouldBe` (VotePassed, True)

  describe "labelState" $ do
    it "picks the most specific label" $ do
      labelState (voteLabels settings) ["gitvote", "gitvote/passed"] `shouldBe` VotePassed
      labelState (voteLabels settings) ["gitvote"] `shouldBe` VoteCancelled
      labelState (voteLabels settings) [] `shouldBe` VoteNone

  describe "decide" $ do
    let factsOf labels given = VoteFacts{voteFactsLabels = labels, voteFactsComments = Just given, voteFactsProposalLabels = Right [], voteFactsLatestReport = Nothing}
        unreadProposal facts = facts{voteFactsProposalLabels = Left "GitHub answered 500"}

    it "gives an open vote the level of the gate list, and says its terms in whole sentences" $ do
      let result = decide settings (factsOf ["gitvote", "gitvote/open"] [created, status])
      gateLevel result `shouldBe` GateFlag
      gateSummary result
        `shouldBe` "A vote is open on this issue, opened by alice on 2026-11-01. It closes by 2026-11-22 at the latest. It runs for 21days and passes if at least 50% of the binding votes are in favor."

    it "passes a vote that passed, with the share in favor" $ do
      let result = decide settings (factsOf ["gitvote", "gitvote/passed"] [created, status, closedPassed])
      gateLevel result `shouldBe` GatePass
      gateSummary result `shouldBe` "The last vote on this issue passed on 2026-11-22 (75.00% in favor)."

    it "flags labels that disagree with the comments" $ do
      let result = decide settings (factsOf ["gitvote", "gitvote/open"] [created, closedPassed])
      gateLevel result `shouldBe` GateFlag
      gateSummary result `shouldSatisfy` T.isInfixOf "The gitvote labels say open, but the vote comments say passed."

    it "flags a vote that was opened before the delivery report's last change" $ do
      let facts = (factsOf ["gitvote", "gitvote/passed"] [created, closedPassed]){voteFactsLatestReport = Just t1}
          result = decide settings facts
      gateLevel result `shouldBe` GateFlag
      gateSummary result `shouldSatisfy` T.isInfixOf "The vote was opened on 2026-11-01, before the delivery report's last change on 2026-11-08."

    it "flags an open vote on the proposal's pull request" $ do
      let facts = (factsOf [] []){voteFactsProposalLabels = Right ["gitvote/open"]}
      gateLevel (decide settings facts) `shouldBe` GateFlag

    it "is unknown, and says why, when the gate list asks for the proposal's pull request and it could not be read" $ do
      let facts = unreadProposal (factsOf [] [])
          result = decide settings facts
      gateLevel result `shouldBe` GateUnknown
      gateSummary result
        `shouldBe` "No GitVote vote on this issue. The bot could not read whether a vote is open on the proposal's pull request: GitHub answered 500."
      gateLevel (decide settings{voteAlsoFlag = []} facts) `shouldBe` GatePass

    it "flags an open vote on the issue, or labels that disagree, though the proposal's pull request could not be read" $ do
      let levelWith = gateLevel . decide settings . unreadProposal . factsOf ["gitvote", "gitvote/open"]
      levelWith [created, status] `shouldBe` GateFlag
      levelWith [created, closedPassed] `shouldBe` GateFlag

    it "is unknown when the gate list names a condition it does not know" $ do
      let result = decide settings{voteAlsoFlag = ["opened_on_a_tuesday"]} (factsOf [] [])
      gateLevel result `shouldBe` GateUnknown
      gateSummary result `shouldSatisfy` T.isInfixOf "opened_on_a_tuesday"

-- The settings, the comments and their pieces ---------------------------

compiled :: IO VoteSettings
compiled = do
  let entry =
        GateEntry
          { gateEntryId = "open-vote"
          , gateEntryTitle = Nothing
          , gateEntrySettings = Object (KeyMap.fromList [("id", String "open-vote")])
          }
  outcome <- compileVoteSettings entry
  either (fail . T.unpack) pure outcome

comments :: [Comment]
comments = [created, status]

createdBody, statusBody, closedPassedBody, cancelledBody :: Text
createdBody =
  T.unlines
    [ "## Vote created (issue)"
    , "**@alice** has called for a vote."
    , ""
    , "The vote will be open for `21days`. It will pass if at least `50%` of the binding votes are in favor."
    ]
statusBody =
  T.unlines
    [ "## Vote status"
    , "In favor: `60.00%`"
    ]
closedPassedBody =
  T.unlines
    [ "## Vote closed (issue)"
    , "The vote **passed** with 75.00% in favor."
    , "In favor: `75.00%`"
    ]
cancelledBody =
  T.unlines
    [ "## Vote cancelled (issue)"
    , "The vote was cancelled by **@bob**."
    ]

created, status, closedPassed, cancelled :: Comment
created = voteAppComment 1 "git-vote[bot]" createdBody t0
status = voteAppComment 2 "git-vote[bot]" statusBody t1
closedPassed = voteAppComment 3 "git-vote[bot]" closedPassedBody t2
cancelled = voteAppComment 4 "git-vote[bot]" cancelledBody t3

-- | A comment on issue 7, never edited.
voteAppComment :: Int -> Text -> Text -> UTCTime -> Comment
voteAppComment ident author body time =
  Comment
    { commentId = ident
    , commentAuthor = author
    , commentBody = body
    , commentCreatedAt = time
    , commentUpdatedAt = time
    , commentUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/7#issuecomment-" <> T.pack (show ident)
    , commentNodeId = ""
    }

t0, t1, t2, t3 :: UTCTime
t0 = at "2026-11-01T10:00:00Z"
t1 = at "2026-11-08T10:00:00Z"
t2 = at "2026-11-22T10:00:00Z"
t3 = at "2026-11-23T10:00:00Z"

at :: Text -> UTCTime
at stamp = parseTimeOrError True defaultTimeLocale "%FT%TZ" (T.unpack stamp)

addDaysUTCTime :: Int -> UTCTime -> UTCTime
addDaysUTCTime days = addUTCTime (fromIntegral (days * 86400))
