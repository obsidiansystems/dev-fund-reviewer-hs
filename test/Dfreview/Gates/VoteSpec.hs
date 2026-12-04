-- | Tests of the vote gate's reading of the vote comments and its decision.
module Dfreview.Gates.VoteSpec (spec) where

import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime, addUTCTime)
import Data.Time.Format (defaultTimeLocale, parseTimeOrError)
import Dfreview.Gates.Config (GateEntry (..))
import Dfreview.Gates.Vote.Read (labelState, readVote, readVoteComments)
import Dfreview.Gates.Vote.Settings (compileVoteSettings)
import Dfreview.Gates.Vote.Types (VoteRound (..), VoteSettings (..), VoteState (..), VoteView (..))
import Dfreview.GitHub (Comment (..))
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = do
  settings <- runIO compiled
  let viewOf given = readVote settings ["gitvote"] (Just given)

  describe "readVoteComments" $ do
    it "keeps only the vote app's comments, by their heading" $ do
      let found = readVoteComments settings (comments ++ [Comment 9 "someone" "hello" t0 t0 ""])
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
created = Comment 1 "git-vote[bot]" createdBody t0 t0 "https://github.com/canton-foundation/canton-dev-fund/issues/7#issuecomment-1"
status = Comment 2 "git-vote[bot]" statusBody t1 t1 "https://github.com/canton-foundation/canton-dev-fund/issues/7#issuecomment-2"
closedPassed = Comment 3 "git-vote[bot]" closedPassedBody t2 t2 "https://github.com/canton-foundation/canton-dev-fund/issues/7#issuecomment-3"
cancelled = Comment 4 "git-vote[bot]" cancelledBody t3 t3 "https://github.com/canton-foundation/canton-dev-fund/issues/7#issuecomment-4"

t0, t1, t2, t3 :: UTCTime
t0 = at "2026-11-01T10:00:00Z"
t1 = at "2026-11-08T10:00:00Z"
t2 = at "2026-11-22T10:00:00Z"
t3 = at "2026-11-23T10:00:00Z"

at :: Text -> UTCTime
at stamp = parseTimeOrError True defaultTimeLocale "%FT%TZ" (T.unpack stamp)

addDaysUTCTime :: Int -> UTCTime -> UTCTime
addDaysUTCTime days = addUTCTime (fromIntegral (days * 86400))
