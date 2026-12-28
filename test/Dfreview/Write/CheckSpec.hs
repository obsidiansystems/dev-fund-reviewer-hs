-- | Tests of the writer's pure checks: what it accepts, what it refuses and
-- what is left of a comment without that, when a later run has written over
-- the bot comment, when the text for a run that could not finish is due in
-- it, and which reaction acknowledges a comment.
module Dfreview.Write.CheckSpec (spec) where

import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Config (commentMarker)
import Dfreview.GitHub (GhError (..))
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
    , startRun = RunInfo 7 1 time ByManual Review Nothing (Just False) False False Nothing False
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
    it "reads a backtick after a backslash as text, as GitHub does" $
      map (isLeft . checkComment . comment) ["Ask \\`@alice\\`.", "It reads \\`flag, see `@acme/sdk`.", "Under C:\\\\`@acme/sdk`."]
        `shouldBe` [True, False, False]
    it "refuses a line that starts a command" $
      checkComment (comment "/verify @alice") `shouldSatisfy` isLeft

  describe "withoutRefused" $ do
    let left body = withoutRefused (comment (T.intercalate "\n" body))
    it "leaves out the lines a person added that mention somebody or start a command, and the writer takes the rest" $ do
      left ["The review.", "@champ please look", "  /verify", "Its end."] `shouldBe` comment "The review.\nIts end."
      checkComment (left ["The review.", "@champ please look", "/verify", "```", "/usr/bin/env node", "```"]) `shouldBe` Right ()
    it "keeps a mention in inline or fenced code, and any comment the writer takes as it is" $
      left ["`@acme/sdk`", "```", "@acme/sdk 1.0.0", "```"] `shouldBe` comment "`@acme/sdk`\n```\n@acme/sdk 1.0.0\n```"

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

  describe "failureTextDue" $ do
    let refusal = GhStatus 422 "Validation Failed"
        firstReview = start{startState = emptyState 1}
        secondReview = start{startState = (startState start){stateLastRun = Just 5}}
    it "says yes when GitHub refused the review's comment" $
      [failureTextDue err (Just (live 5)) secondReview | err <- [GhNotFound, GhStatus 403 "", GhStatus 429 "", refusal]]
        `shouldSatisfy` all (== Right ())
    it "says yes on an issue's first review, where the comment holds only the start's status line" $
      failureTextDue refusal (Just (emptyState 1)) firstReview `shouldBe` Right ()
    it "says no, and why, after an error of GitHub's own or a broken connection, whatever the comment shows" $
      [failureTextDue err shown secondReview | err <- [GhStatus 500 "", GhStatus 502 "", GhFailed "timeout"], shown <- [Nothing, Just (live 5), Just (live 7)]]
        `shouldSatisfy` all (== Left "the review may be on the issue all the same, so nothing more was written")
    it "says yes when there is no bot comment to edit, its state cannot be read, or it names no last run" $
      [failureTextDue refusal shown secondReview | shown <- [Nothing, Just (emptyState 1)]]
        `shouldSatisfy` all (== Right ())
    it "says no, and why, when the comment shows this run's review, which an earlier attempt of the job posted" $
      map (failureTextDue refusal (Just (live 7))) [firstReview, secondReview]
        `shouldSatisfy` all (== Left "the bot comment shows a review posted since this run started, so nothing was written over it")
    it "says yes when the start had found this run's review there, as after all jobs ran again" $
      failureTextDue refusal (Just (live 7)) start `shouldBe` Right ()

  describe "postedSince" $
    it "gives a reason only when the comment shows another review than the start found there" $
      [isJust (postedSince shown start) | shown <- [Nothing, Just (emptyState 1), Just (live 7), Just (live 8)]]
        `shouldBe` [False, False, False, True]

  describe "ackReaction" $
    it "gives a +1 to a /wrong mark, a confused reaction to a /verify in any letter case, and none to another comment" $
      map ackReaction ["/wrong a1b2c3 the link is dead", "/verify", "/Verify @alice", "/VERIFY\r\nPlease.", "/verify me", "please /verify", "The report."]
        `shouldBe` [Just "+1", Just "confused", Just "confused", Just "confused", Nothing, Nothing, Nothing]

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
