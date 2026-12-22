-- | Tests of the writer's pure checks: what it accepts, what it refuses, and
-- when a later run has written over the bot comment.
module Dfreview.Write.CheckSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Config (commentMarker)
import Dfreview.Types.People (noTagging)
import Dfreview.Types.Run (BotInfo (..), Mode (..), RunInfo (..), Trigger (..))
import Dfreview.Types.State (BotState (..), RunEntry (..), emptyState)
import Dfreview.Types.Writes (StartArtifact (..))
import Dfreview.Write.Check
import Test.Hspec

time :: UTCTime
time = UTCTime (fromGregorian 2026 1 1) 0

state :: Text
state = "<!-- dfreview:state {\"v\":1,\"issue\":1} -->"

comment :: Text -> Text
comment body = commentMarker <> "\n" <> state <> "\n\n" <> body

start :: StartArtifact
start =
  StartArtifact
    { startIssue = 1
    , startRun = RunInfo 7 1 time ByManual Review Nothing False False Nothing False
    , startGo = True
    , startReason = ""
    , startDeadline = time
    , startAsOf = Nothing
    , startBot = BotInfo "reviewer[bot]" "commit" "0.3.0"
    , startState = (emptyState 1){stateLastRun = Just 7, stateRuns = [RunEntry 7 time (Just "alice") ByManual True False]}
    , startComment = Nothing
    , startOnFailure = Nothing
    , startReaction = Nothing
    , startGrantees = []
    , startChampions = []
    , startReviewers = []
    , startTagging = noTagging
    , startAreas = []
    }

spec :: Spec
spec = do
  describe "checkComment" $ do
    it "accepts the marker, a state line and a report that mentions nobody" $
      checkComment (comment "A line about `@nobody` in code.") `shouldBe` Right ()
    it "refuses a comment that does not start with the marker" $
      checkComment ("Hello\n" <> state <> "\nbody") `shouldSatisfy` isLeft
    it "refuses a comment whose second line is not a state line" $
      checkComment (commentMarker <> "\n\nbody") `shouldSatisfy` isLeft
    it "refuses a comment longer than GitHub takes" $ do
      let long = comment (T.replicate 65_000 "a")
      checkComment long `shouldSatisfy` isLeft
    it "refuses a live mention outside code" $
      checkComment (comment "Ping @alice about this.") `shouldSatisfy` isLeft
    it "ignores a mention inside a fenced block" $
      checkComment (comment "```\n@alice\n```") `shouldBe` Right ()
    it "ignores a mention inside inline code" $
      checkComment (comment "Run `notify @alice` later.") `shouldBe` Right ()
    it "refuses a mention after a stray backtick, which GitHub shows as text" $
      checkComment (comment "The ` key, then @alice.") `shouldSatisfy` isLeft
    it "refuses a line that starts a command" $
      checkComment (comment "/verify @alice") `shouldSatisfy` isLeft

  describe "checkCc" $ do
    it "accepts one to three logins the verify job allowed" $
      checkCc ["alice", "bob"] "cc @alice @bob\nHeads-up on A1." `shouldBe` Right ()
    it "refuses a cc comment with no login" $
      checkCc ["alice"] "cc\nHeads-up on A1." `shouldSatisfy` isLeft
    it "refuses more than three logins" $
      checkCc ["a", "b", "c", "d"] "cc @a @b @c @d" `shouldSatisfy` isLeft
    it "refuses a login the verify job did not allow" $
      checkCc ["alice"] "cc @alice @mallory" `shouldSatisfy` isLeft
    it "refuses a mention below the first line" $
      checkCc ["alice"] "cc @alice\nAsk @bob." `shouldSatisfy` isLeft
    it "refuses words after the logins on the first line" $
      checkCc ["alice"] "cc @alice please look" `shouldSatisfy` isLeft

  describe "checkLogin" $ do
    it "accepts a GitHub login of one to 39 characters, hyphens counted" $
      map checkLogin ["a", "alice", "a-b1", T.replicate 39 "a", "a" <> T.replicate 19 "-a"] `shouldBe` replicate 5 (Right ())
    it "refuses anything else, so that a status line holds the login and nothing more" $
      filter (not . isLeft . checkLogin) ["", "-alice", "alice-", "a--b", "x[bot]", "alicé", "alice\n", "alice\n/verify", "@alice", T.replicate 40 "a", "aa" <> T.replicate 19 "-a"] `shouldBe` []

  describe "movedOn" $ do
    it "sees a run newer than this one that the start did not know" $
      movedOn (live 8) start `shouldBe` True
    it "does not see this run's own state" $
      movedOn (live 7) start `shouldBe` False
    it "does not see a run the start already knew" $
      let known = start{startState = (startState start){stateRuns = RunEntry 8 time Nothing ByDaily False False : stateRuns (startState start)}}
       in movedOn (live 8) known `shouldBe` False

live :: Int -> BotState
live run =
  (emptyState 1)
    { stateLastRun = Just run
    , stateRuns = [RunEntry 6 time Nothing ByDaily False False]
    }

isLeft :: Either a b -> Bool
isLeft result = case result of
  Left _ -> True
  Right _ -> False
