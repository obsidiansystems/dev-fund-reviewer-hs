-- | The writer's commands on a GitHub in memory: which comment each one
-- edits or posts, what it refuses before it writes, when it reads the board
-- and sets the Status and with which token, and what board.json and
-- publish.json then say.
module Dfreview.Write.MainSpec (spec) where

import Control.Exception (IOException, try)
import Control.Monad (forM_)
import Data.Aeson (Value (Null), object, (.=))
import Data.List (find, isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Artifact (Name (..), fileName, readArtifact, writeArtifact)
import Dfreview.Board (BoardRead, BoardView (..), StatusChange (..))
import Dfreview.Board.TestAnswers (boardWith, fundBoardId, graphql, isStatusWrite, onBoard, person, projectData, statusChange, statusWrites)
import Dfreview.Config (commentMarker)
import Dfreview.Environment (inActions, withVariable, withVariables)
import Dfreview.GitHub (Comment (..), GitHub (..))
import Dfreview.StandIn (Answers, Call (..), answering, answeringAfter, issueAnswers, issueComment, issuesPath)
import Dfreview.State (stateLine, withState)
import Dfreview.Types.People (noTagging)
import Dfreview.Types.Run (BotInfo (..), Mode (..), RunInfo (..), Trigger (..))
import Dfreview.Types.State (BotState (..), emptyState)
import Dfreview.Types.Writes (BoardOutcome (..), CommentWrite (..), FinalArtifact (..), PublishRecord (..), Reaction (..), StartArtifact (..))
import Dfreview.Write.Check (checkComment)
import Dfreview.Write.Main (UnlinkedReport (..), unlinkedWrite, writeAck, writePublish, writeStart, writeUnlinked)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Error (ioeGetErrorString, isUserError)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = do
  describe "writeStart" $ do
    it "edits the App's own bot comment, and posts one rather than edit a copy by another App or a person" $ do
      (gh, calls) <- answering afterRun6
      inRun (naming Nothing) Nothing (writeStart gh) `shouldReturn` ["the bot comment with the status line: edited comment 102", "a eyes reaction on the comment that started the run"]
      requests (writing calls) `shouldReturn` ["PATCH comments/102", "POST comments/55/reactions"]
      (copies, copiesCalls) <- answering (issueWith others)
      _ <- inRun (naming Nothing) Nothing (writeStart copies)
      requests (writing copiesCalls) `shouldReturn` ["POST 7/comments", "POST comments/55/reactions"]

    it "refuses a named comment that is not the App's bot comment on this issue, or that a later run has written, and writes nothing" $ do
      (gh, calls) <- answering (issueWith (commentsAfter 8 <> [comment 103 bot cc]))
      -- another App's copy, a person's, the App's cc comment, its bot comment on another issue, and the one run 8 wrote
      forM_ [(7, 100), (7, 101), (7, 103), (8, 102), (7, 102)] $ \(number, ident) ->
        startRefused gh (naming (Just ident)){startIssue = number}
      requests calls `shouldReturn` ["GET comments/100", "GET comments/101", "GET comments/103", "GET comments/102", "GET comments/102"]

    it "takes a start.json only with its job's digest, for this App and, in Actions, of this run" $ do
      (gh, calls) <- answering afterRun6
      let inActionsRun ident = inActions . withVariable "GITHUB_RUN_ID" ident . writeStart gh
      -- no digest, and the digest of another file
      forM_ ["", otherDigest] $ \digest ->
        inRun start Nothing (withVariable "DFREVIEW_DIGEST_START" digest . writeStart gh) `shouldThrow` isUserError
      startRefused gh start{startBot = (startBot start){botLogin = "helper[bot]"}}
      inRun start Nothing (inActionsRun "8") `shouldThrow` isUserError
      requests calls `shouldReturn` []
      _ <- inRun start Nothing (inActionsRun "7")
      requests (writing calls) `shouldReturn` ["PATCH comments/102", "POST comments/55/reactions"]

    it "refuses a run of another repository, or with no App slug, before it asks GitHub for anything" $ do
      (gh, calls) <- answering afterRun6
      forM_ [("GITHUB_REPOSITORY", "acme/widget"), ("DFREVIEW_APP_SLUG", "")] $ \(name, value) ->
        inRun start Nothing (withVariable name value . writeStart gh) `shouldThrow` ((name `isInfixOf`) . ioeGetErrorString)
      requests calls `shouldReturn` []

    it "posts no text that mentions someone, and adds no reaction to a comment that did not start the run" $ do
      (gh, calls) <- answering afterRun6
      mapM_ (startRefused gh) [start{startComment = Just mentioning}, start{startComment = Nothing, startReaction = Just (Reaction 101 "eyes")}]
      requests calls `shouldReturn` []

    it "writes nothing for a measurement, and refuses one that asks for a comment or a reaction" $ do
      (gh, calls) <- answering afterRun6
      inRun measuring Nothing (writeStart gh) `shouldReturn` []
      mapM_ (startRefused gh) [measuring{startComment = startComment start}, measuring{startReaction = startReaction start}]
      requests calls `shouldReturn` []

    it "reads the board with the board's own token and writes it into board.json for the gates, or why it could not be read" $ do
      let afterStart boardAnswers = do
            (gh, calls) <- answering (withBoard boardAnswers afterRun6)
            inRun start Nothing $ \dir -> do
              said <- withVariable "DFREVIEW_BOARD_TOKEN" "board-token" (writeStart gh{gitHubToken = Just "app-token"} dir)
              board <- readArtifact Map.empty dir Board :: IO BoardRead
              tokens <- map callToken . filter ((== "/graphql") . callPath) <$> calls
              pure (last said, (\view -> (viewCurrentStatus view, map statusChangeBy (viewStatusChanges view))) <$> board, tokens)
          notFound = "project 5 of canton-foundation was not found"
      afterStart (boardWith [onBoard "In Progress"] [statusChange fundBoardId "2026-12-01T09:00:00Z" Null, statusChange fundBoardId "2026-12-01T09:30:00Z" person])
        `shouldReturn` ("the board was read for the gates", Right (Just "In Progress", [Just "a-reviewer", Nothing]), replicate 2 (Just "board-token"))
      afterStart (const (200, graphql (projectData Null)))
        `shouldReturn` ("the board for the gates was not read: " <> notFound, Left notFound, [Just "board-token"])

    it "asks for no board and writes no board.json when it was given no token for it" $ do
      (gh, calls) <- answering afterRun6
      inRun start Nothing $ \dir -> do
        _ <- writeStart gh dir
        doesFileExist (dir </> fileName Board) `shouldReturn` False
      filter ((== "/graphql") . callPath) <$> calls `shouldReturn` []

  describe "writePublish" $ do
    it "writes nothing over a bot comment that a later run has written since this run started, whether or not verify finished" $ do
      (gh, calls) <- answering (issueWith (commentsAfter 8))
      forM_ [Just final, Nothing] $ \finalFile ->
        published gh start finalFile `shouldWriteNothing` "the bot comment has moved on since this run started"
      requests calls `shouldReturn` ["GET comments/102", "GET comments/102"]

    it "writes start.json's text for a failed run over the bot comment when verify did not finish" $ do
      (gh, calls) <- answering afterRun6
      published gh start Nothing `shouldReturn` wrote [failureEdited] "The run did not finish, so the board is left as it is."
      map callBody <$> writing calls `shouldReturn` [object ["body" .= botText failed]]

    it "writes no such text over this run's own review, as when GitHub runs some of its jobs again and one of them fails" $ do
      (gh, calls) <- answering (issueWith (commentsAfter 7))
      published gh start Nothing
        `shouldReturn` wrote
          ["the text of a run that could not finish was not written: the bot comment shows a review posted since this run started, so nothing was written over it"]
          "The run did not finish, so the board is left as it is."
      writing calls `shouldReturn` []

    it "sends the review again after an answer of 502" $ do
      (gh, calls) <- answeringAfter $ \earlier call ->
        if callMethod call == "PATCH" && all ((/= "PATCH") . callMethod) earlier then (502, object []) else afterRun6 call
      published gh start (Just reviewAlone) `shouldReturn` wrote [reviewEdited] "The run leaves the Status as it is."
      requests (writing calls) `shouldReturn` ["PATCH comments/102", "PATCH comments/102"]

    it "posts the review as a new comment when the bot comment was deleted since the run started, or edits the one that the start posted in its place" $ do
      (gh, calls) <- answering (issueWith others)
      published gh start (Just reviewAlone) `shouldReturn` wrote ["the bot comment: posted comment 900"] "The run leaves the Status as it is."
      requests (writing calls) `shouldReturn` ["POST 7/comments"]
      (replaced, _) <- answering (issueWith (others <> [comment 104 bot (botText started)]))
      published replaced start (Just reviewAlone) `shouldReturn` wrote ["the bot comment: edited comment 104"] "The run leaves the Status as it is."

    it "writes nothing when GitHub refuses the read of the bot comment that start.json names, and looks for no other one" $ do
      (gh, calls) <- answering (refusing "GET comments/102" afterRun6)
      published gh start (Just final) `shouldWriteNothing` "GitHub answered 403"
      requests calls `shouldReturn` ["GET comments/102"]

    it "writes an issue's first review over the bot comment that the start posted, which start.json and final.json do not name" $ do
      (gh, _) <- answering (issueWith (others <> [comment 102 bot (botText started)]))
      published gh (naming Nothing){startState = emptyState 7} (Just reviewAlone{finalComment = (finalComment final){commentWriteId = Nothing}})
        `shouldReturn` wrote [reviewEdited] "The run leaves the Status as it is."

    it "writes nothing of a file that is not of this run or breaks the posting checks, and says why in publish.json" $ do
      (gh, calls) <- answering afterRun6
      published gh start (Just final{finalRun = 8}) `shouldWriteNothing` "final.json is not of this run"
      published gh start (Just final{finalIssue = 8}) `shouldWriteNothing` "final.json is not of this run"
      published gh start (Just final{finalComment = (finalComment final){commentWriteId = Just 101}}) `shouldWriteNothing` "final.json names another bot comment than start.json"
      published gh start (Just final{finalComment = mentioning}) `shouldWriteNothing` "final.json: the comment mentions @grantee-one"
      published gh start (Just final{finalAllowTags = ["grantee-one"]}) `shouldWriteNothing` "the cc comment tags reviewer-one, which the verify job did not allow"
      published gh start (Just final{finalReaction = Just (Reaction 101 "rocket")}) `shouldWriteNothing` "comment 101 is not the comment that started the run"
      published gh start{startOnFailure = Just mentioning} Nothing `shouldWriteNothing` "start.json's onFailure: the comment mentions @grantee-one"
      requests calls `shouldReturn` []

    it "writes nothing of a final.json that does not have its job's digest" $ do
      (gh, calls) <- answering afterRun6
      inRun start (Just final) (withVariable "DFREVIEW_DIGEST_FINAL" otherDigest . writePublish gh) `shouldThrow` isUserError
      requests calls `shouldReturn` []

    it "refuses a run of another repository, and a start.json of another App or, in Actions, of another run, before it asks GitHub for anything" $ do
      (gh, calls) <- answering afterRun6
      let refused startFile environment = inRun startFile (Just final) (environment . writePublish gh) `shouldThrow` isUserError
      refused start (withVariable "GITHUB_REPOSITORY" "acme/widget")
      refused start{startBot = (startBot start){botLogin = "helper[bot]"}} id
      refused start (inActions . withVariable "GITHUB_RUN_ID" "8")
      requests calls `shouldReturn` []

    it "posts no cc comment when the App's cc comment is on the issue or verify allowed nobody" $
      forM_ [([comment 103 bot cc], ["reviewer-one"]), ([], [])] $ \(stored, allowed) -> do
        (gh, calls) <- answering (issueWith (commentsAfter 6 <> stored))
        published gh start (Just final{finalAllowTags = allowed})
          `shouldReturn` wrote [reviewEdited, rocket] "The run leaves the Status as it is."
        requests (writing calls) `shouldReturn` ["PATCH comments/102", "POST comments/55/reactions"]

    it "posts the cc comment when the issue has only another account's copy of it and another cc comment of the App's" $ do
      (gh, calls) <- answering (issueWith (commentsAfter 6 <> [comment 103 "grantee-one" cc, comment 104 bot "cc @reviewer-one\nA heads-up on A2."]))
      _ <- published gh start (Just final)
      requests (writing calls) `shouldReturn` ["PATCH comments/102", "POST 7/comments", "POST comments/55/reactions"]

    it "posts no cc comment when GitHub does not give the issue's comments, and goes on to the reaction before it stops with that error" $ do
      (gh, calls) <- answering (refusing "GET 7/comments?per_page=100&page=1" afterRun6)
      record <- published gh start (Just final)
      record `shouldSatisfy` stoppedWith ccFailed
      requests (writing calls) `shouldReturn` ["PATCH comments/102", "POST comments/55/reactions"]

    it "goes on past a reaction GitHub refuses, and says in publish.json that it was not added" $ do
      (gh, _) <- answering (refusing "POST comments/55/reactions" afterRun6)
      published gh start (Just final)
        `shouldReturn` wrote [reviewEdited, ccPosted, rocket <> " (not added: GitHub answered 403)"] "The run leaves the Status as it is."

    it "writes start.json's text for a failed run when GitHub refuses the review's comment, and stops with an error" $ do
      let review = object ["body" .= commentWriteBody (finalComment final)]
      (gh, _) <- answering (\call -> if callBody call == review then (422, object []) else afterRun6 call)
      record <- published gh start (Just final)
      publishWrites record `shouldBe` [failureEdited]
      record `shouldSatisfy` stoppedWith "the review's comment was refused: GitHub answered 422"

    it "says in publish.json that nothing was written when GitHub refuses that text too" $ do
      (gh, _) <- answering (refusing "PATCH comments/102" afterRun6)
      published gh start (Just final) `shouldWriteNothing` "GitHub answered 403; writing that the run could not finish failed too"

    it "writes nothing more when GitHub answers the review's comment with a server error, since the review may be on the issue" $ do
      (gh, calls) <- answering (\call -> if callMethod call == "PATCH" then (500, object []) else afterRun6 call)
      published gh start (Just final) `shouldWriteNothing` "GitHub answered 500; the review may be on the issue all the same, so nothing more was written"
      requests (writing calls) `shouldReturn` ["PATCH comments/102"]

    it "writes nothing for a measurement, whether or not it finished, and refuses one that asks to post" $ do
      (gh, calls) <- answering afterRun6
      let measured = final{finalPost = False, finalComment = CommentWrite Nothing (botText "Measured."), finalReaction = Nothing}
      published gh measuring (Just measured) `shouldReturn` wrote [] "A measurement leaves the board as it is."
      published gh measuring Nothing `shouldReturn` wrote [] "The run did not finish, so the board is left as it is."
      published gh measuring (Just measured{finalPost = True}) `shouldWriteNothing` "final.json of a measurement asks to post"
      published gh measuring{startOnFailure = startOnFailure start} Nothing `shouldWriteNothing` "start.json's onFailure is of a measurement"
      requests calls `shouldReturn` []

    it "writes everything but the Status when the run asks for one and no board token was given, and then stops with an error" $ do
      (gh, _) <- answering afterRun6
      record <- publishedStatus "" gh final
      publishWrites record `shouldBe` [reviewEdited, ccPosted, rocket]
      record `shouldSatisfy` stoppedWith "the run asks for a Status, and DFREVIEW_BOARD_TOKEN was not given"

    it "sets the Status with the board's own token once the review is written, and says so in publish.json" $ do
      (gh, calls) <- answeringAfter (onFundBoard [])
      publishedStatus "board-token" gh{gitHubToken = Just "app-token"} reviewAlone `shouldReturn` wrote [reviewEdited] statusSet
      map (\call -> (worded call, callToken call)) <$> calls
        `shouldReturn` [("GET comments/102", Just "app-token"), ("PATCH comments/102", Just "app-token")] <> replicate 4 ("POST /graphql", Just "board-token")

    it "goes on to the reaction and the Status when GitHub refuses the cc comment, and names that error in publish.json whether or not the Status fails too" $ do
      (gh, _) <- answeringAfter (refusing "POST 7/comments" . onFundBoard [])
      forM_ [("board-token", ccFailed <> "; " <> statusSet), ("", "DFREVIEW_BOARD_TOKEN was not given")] $ \(boardToken, why) -> do
        record <- publishedStatus boardToken gh final
        publishWrites record `shouldBe` [reviewEdited, ccFailed, rocket]
        record `shouldSatisfy` stoppedWith why

    it "writes everything else, and then stops with an error that says why, when it cannot set the Status" $ do
      let unset =
            [ (const (200, graphql (projectData Null)), 0, "the board was not written: project 5 of canton-foundation was not found")
            , (boardWith [] [], 0, "the Status was not set: the issue has no item on the board, and the bot does not add items")
            , (boardWith [onBoard "In Progress"] [], 1, "the Status was not confirmed: the Status reads \"In Progress\" after the write")
            ]
      forM_ unset $ \(board, sent, why) -> do
        (gh, calls) <- answering (withBoard board afterRun6)
        record <- publishedStatus "board-token" gh final
        publishWrites record `shouldBe` [reviewEdited, ccPosted, rocket]
        record `shouldSatisfy` stoppedWith why
        length . statusWrites <$> calls `shouldReturn` sent

    it "edits the review that an earlier attempt of the job wrote, posts no second cc comment and sets the Status" $ do
      let afterAttempt = issueWith (commentsAfter 7 <> [comment 103 bot cc])
      (gh, _) <- answeringAfter (\earlier -> withBoard (onFundBoard [] earlier) afterAttempt)
      publishedStatus "board-token" gh final `shouldReturn` wrote [reviewEdited, rocket] statusSet

    it "leaves a person's move of the Status as it is until the delivery report changes after it" $ do
      let boardText reportChangedAt = do
            (gh, _) <- answeringAfter (onFundBoard [statusChange fundBoardId "2026-12-01T09:30:00Z" person])
            publishBoard <$> publishedStatus "board-token" gh reviewAlone{finalReportChangedAt = reportChangedAt}
      boardText Nothing `shouldReturn` "The Status was left as it is: a person changed the Status after the bot last wrote, and the report has not changed since."
      boardText (Just time) `shouldReturn` statusSet

  describe "writeAck" $
    it "adds +1 to a /wrong mark and confused to a /verify, and no reaction to another comment" $ do
      (gh, calls) <- answering (issueWith (commentsAfter 6 <> [comment 56 "reviewer-one" "/wrong a1 The link is dead."]))
      mapM_ (writeAck gh) [56, 55]
      writeAck gh 101 `shouldThrow` isUserError
      map callBody <$> writing calls `shouldReturn` [object ["content" .= ("+1" :: Text)], object ["content" .= ("confused" :: Text)]]

  describe "writeUnlinked" $ do
    it "writes the status line into the App's own bot comment, and says why it writes nothing while a review runs" $ do
      let reporting stored = do
            (gh, calls) <- answering (issueWith stored)
            said <- inRun start Nothing (const (writeUnlinked gh unlinked))
            (said,) <$> requests (writing calls)
      reporting (commentsAfter 6) `shouldReturn` ("the bot comment with the status line: edited comment 102", ["PATCH comments/102"])
      reporting [comment 102 bot (botText started)] `shouldReturn` ("the bot comment shows a review running, so nothing was written", [])

    it "refuses a run of another repository, and an account that is no GitHub login, before it asks GitHub for anything" $ do
      (gh, calls) <- answering afterRun6
      let refused report environment = inRun start Nothing (const (environment (writeUnlinked gh report))) `shouldThrow` isUserError
      refused unlinked (withVariable "GITHUB_REPOSITORY" "acme/widget")
      refused unlinked{unlinkedLogin = "outsider\n/verify"} id
      requests calls `shouldReturn` []

  describe "unlinkedWrite" unlinkedWriteSpec

-- | What the writer writes for a delivery report by an account not linked
-- to the grant, given the issue's comments, or why it writes nothing.
unlinkedWriteSpec :: Spec
unlinkedWriteSpec = do
  it "posts the bot comment, with the issue's empty state and the line, when the issue has none" $ do
    written [report] `shouldBe` Right CommentWrite{commentWriteId = Nothing, commentWriteBody = firstBody line}
    checkComment (firstBody line) `shouldBe` Right ()

  it "names no /verify in the line when one would not link the account" $
    unlinkedWrite bot unlinked{unlinkedLinkable = False} []
      `shouldBe` Right CommentWrite{commentWriteId = Nothing, commentWriteBody = firstBody "**Status:** A delivery report by `outsider` was found. This account is not linked to the grant."}

  it "sets the line in place of the status line of a bot comment that holds no review, such as a first run's that could not finish" $
    written [botComment ["**Status:** Run 9 could not finish; `/verify` repeats it. Any earlier review is below."], report]
      `shouldBe` Right CommentWrite{commentWriteId = Just 55, commentWriteBody = botBody [line]}

  it "sets the line above a posted review, and keeps the bot comment's state and the review" $
    written [botComment [review], report]
      `shouldBe` Right CommentWrite{commentWriteId = Just 55, commentWriteBody = botBody [line, review]}

  it "leaves out of the bot comment a line that a person added and the writer refuses" $
    written [botComment [review, "@champ please look"], report]
      `shouldBe` Right CommentWrite{commentWriteId = Just 55, commentWriteBody = botBody [line, review]}

  it "writes nothing while the bot comment shows a review running, as the review's end writes the whole comment" $
    written [botComment ["**Status:** Review started by `grantee` (delivery report) at 2026-10-28 10:01 UTC, run 9.", review], report]
      `shouldBe` Left "the bot comment shows a review running"

  it "writes nothing when the bot comment already shows the line, as after a second report or an edit by the account" $
    written [botComment [line, review], report] `shouldBe` Left "the bot comment already shows the status line"

  it "writes nothing when the line would make a posted review longer than GitHub takes, so that the review stays whole" $ do
    -- a posted review of about 63,900 characters, which the writer takes; with the line it is over 64,000
    let long = [review, T.replicate 63_800 "x"]
    checkComment (botBody long) `shouldBe` Right ()
    written [botComment long, report] `shouldBe` Left "the bot comment has no room for the status line"
  where
    line =
      "**Status:** A delivery report by `outsider` was found. This account is not linked to the grant. \
      \A listed reviewer or the milestone's champion can link it and start the review with `/verify @outsider`. \
      \An entry in `.github/dev-fund-reviewer/grantees.yml` links it for every milestone of the grant whose issue names the merged proposal."
    review = "## Milestone review: Milestone 1"
    written = unlinkedWrite bot unlinked
    report = comment 60 "outsider" "Milestone 1 is delivered: https://github.com/acme/widget/releases/tag/v1.0.0"
    firstBody status = T.intercalate "\n" [commentMarker, stateLine (emptyState 7), status]
    botComment below = comment 55 bot (botBody below)
    botBody below = T.intercalate "\n" (commentMarker : stateLine (emptyState 7){stateLinked = ["linked"]} : below)

-- | A comment on issue 7.
comment :: Int -> Text -> Text -> Comment
comment ident author body =
  Comment
    { commentId = ident
    , commentAuthor = author
    , commentBody = body
    , commentCreatedAt = posted
    , commentUpdatedAt = posted
    , commentUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/7#issuecomment-" <> T.pack (show ident)
    , commentNodeId = ""
    }
  where
    posted = UTCTime (fromGregorian 2026 10 28) 36000

-- | A delivery report on issue 7 by an account not linked to the grant,
-- which a listed reviewer's /verify would link.
unlinked :: UnlinkedReport
unlinked = UnlinkedReport{unlinkedIssue = 7, unlinkedLogin = "outsider", unlinkedLinkable = True}

-- | The App's login.
bot :: Text
bot = "dev-fund-reviewer[bot]"

-- | Run 7 on issue 7, which a listed reviewer's /verify started after run
-- 6's review: the status line to write over the bot comment, the text for a
-- run that could not finish, and an eyes reaction on the /verify.
start :: StartArtifact
start =
  StartArtifact
    { startIssue = 7
    , startRun =
        RunInfo
          { runId = 7
          , runAttempt = 1
          , runAt = time
          , runTrigger = ByCommand
          , runMode = Review
          , runStarter = Just "reviewer-one"
          , runTeamStaff = Just False
          , runForce = True
          , runCharged = False
          , runCommentId = Just 55
          , runLocal = False
          }
    , startGo = True
    , startReason = "A listed reviewer asked for a review."
    , startDeadline = time
    , startAsOf = Nothing
    , startBot = BotInfo{botLogin = bot, botCommit = "", botVersion = "0.3.0"}
    , startState = (emptyState 7){stateLastRun = Just 6}
    , startComment = Just (edit started)
    , startOnFailure = Just (edit failed)
    , startReaction = Just (Reaction 55 "eyes")
    , startGrantees = ["grantee-one"]
    , startChampions = []
    , startReviewers = ["reviewer-one"]
    , startTagging = noTagging
    , startAreas = []
    }

-- | Run 7's start, with the bot comment it names to edit.
naming :: Maybe Int -> StartArtifact
naming ident = start{startComment = Just (CommentWrite ident (botText started))}

-- | Run 7's start when it is a measurement: it asks for no write.
measuring :: StartArtifact
measuring = start{startRun = (startRun start){runMode = Measure}, startComment = Nothing, startOnFailure = Nothing, startReaction = Nothing}

-- | Run 7's final.json: the review to write over the bot comment, a cc
-- comment for the listed reviewer, and a rocket on the /verify.
final :: FinalArtifact
final =
  FinalArtifact
    { finalIssue = 7
    , finalRun = 7
    , finalPost = True
    , finalComment = edit "**Status:** Review posted."
    , finalCc = Just cc
    , finalAllowTags = ["reviewer-one"]
    , finalBoard = Nothing
    , finalReaction = Just (Reaction 55 "rocket")
    , finalState = emptyState 7
    , finalReportChangedAt = Nothing
    }

-- | Run 7's final.json without the cc comment and the reaction.
reviewAlone :: FinalArtifact
reviewAlone = final{finalCc = Nothing, finalReaction = Nothing}

-- | When run 7 started.
time :: UTCTime
time = UTCTime (fromGregorian 2026 12 1) 36000

-- | A bot comment as run 7 writes it: the marker, a state line, then this text.
botText :: Text -> Text
botText text = withState (emptyState 7) text

-- | An edit of the bot comment, which then holds this text.
edit :: Text -> CommentWrite
edit text = CommentWrite (Just 102) (botText text)

-- | An edit of the bot comment that breaks the posting checks: its text
-- mentions someone.
mentioning :: CommentWrite
mentioning = edit "Thanks, @grantee-one."

started :: Text
started = "**Status:** Review started by `reviewer-one`."

failed :: Text
failed = "**Status:** Run 7 could not finish."

cc :: Text
cc = "cc @reviewer-one\nA heads-up on A1."

-- | The lines of publish.json for run 7's writes: the review or the text for
-- a run that could not finish over the bot comment, the cc comment or its
-- error, and the reaction.
reviewEdited, failureEdited, ccPosted, ccFailed, rocket :: Text
reviewEdited = "the bot comment: edited comment 102"
failureEdited = "the bot comment, saying the run could not finish: edited comment 102"
ccPosted = "the cc comment: posted comment 900"
ccFailed = "the write of the cc comment failed: GitHub answered 403"
rocket = "a rocket reaction on the comment that started the run"

-- | What publish.json says of the Status once it is set.
statusSet :: Text
statusSet = "The Status was set to \"Ready for Milestone Review\"."

-- | A digest that is neither start.json's nor final.json's.
otherDigest :: String
otherDigest = replicate 64 '0'

-- | The comments of issue 7 other than the bot's: the /verify that started
-- run 7, and copies of the bot comment by another App and by a person.
others :: [Comment]
others = [comment 55 "reviewer-one" "/verify", comment 100 "helper[bot]" copy, comment 101 "grantee-one" copy]
  where
    copy = commentMarker <> "\nA copy of the bot comment."

-- | Issue 7's comments once this run has written the bot comment last, as
-- its state line says.
commentsAfter :: Int -> [Comment]
commentsAfter run = others <> [comment 102 bot (withState (emptyState 7){stateLastRun = Just run} "**Status:** Review posted.")]

-- | What GitHub answers about issue 7 with these comments. A comment is read
-- by its id or in the list, an edit is answered with the comment, a new
-- comment gets the id 900, and a reaction is added.
issueWith :: [Comment] -> Answers
issueWith stored call = case (callMethod call, T.stripPrefix issuesPath (callPath call)) of
  ("POST", Just "7/comments") -> (201, json (comment 900 bot ""))
  (_, Just path)
    | "/reactions" `T.isSuffixOf` path -> (201, object [])
    | Just found <- find (\one -> path == "comments/" <> T.pack (show (commentId one))) stored -> (200, json found)
  _ -> issueAnswers time 7 "" (map json stored) call
  where
    json found = issueComment (commentCreatedAt found) 7 (commentId found) (commentAuthor found) (commentBody found)

-- | What GitHub answers about issue 7 after run 6.
afterRun6 :: Answers
afterRun6 = issueWith (commentsAfter 6)

-- | The first of these answers for the board's queries, and the second for
-- every other request.
withBoard :: Answers -> Answers -> Answers
withBoard boardAnswers otherAnswers call
  | callPath call == "/graphql" = boardAnswers call
  | otherwise = otherAnswers call

-- | Issue 7 on the Fund's board, with these changes of its Status: it reads
-- "In Progress" until a request has set it to "Ready for Milestone Review".
onFundBoard :: [Value] -> [Call] -> Answers
onFundBoard changes earlier = withBoard (boardWith [onBoard current] changes) afterRun6
  where
    current = if any isStatusWrite earlier then "Ready for Milestone Review" else "In Progress"

-- | These answers, but GitHub refuses the request of these words.
refusing :: Text -> Answers -> Answers
refusing refused answer call = if worded call == refused then (403, object []) else answer call

-- | The requests the stand-in was sent, in words.
requests :: IO [Call] -> IO [Text]
requests calls = map worded <$> calls

-- | A request in words: its method and its path past the Fund's issues.
worded :: Call -> Text
worded call = callMethod call <> " " <> fromMaybe path (T.stripPrefix issuesPath path)
  where
    path = callPath call

-- | The requests that write, in order: an edit is a PATCH, a new comment
-- or a reaction a POST.
writing :: IO [Call] -> IO [Call]
writing calls = filter ((`elem` ["PATCH", "POST"]) . callMethod) <$> calls

-- | What publish.json holds after the writer's publish in a run folder of
-- these files, whether or not the publish stopped with an error.
published :: GitHub -> StartArtifact -> Maybe FinalArtifact -> IO PublishRecord
published gh startFile finalFile =
  inRun startFile finalFile $ \dir -> do
    _ <- try (writePublish gh dir) :: IO (Either IOException PublishRecord)
    readArtifact Map.empty dir Publish

-- | What publish.json holds after a publish of run 7 with this board token
-- and this final.json, which is made to ask for the Status of a posted
-- review.
publishedStatus :: String -> GitHub -> FinalArtifact -> IO PublishRecord
publishedStatus boardToken gh finalFile =
  withVariable "DFREVIEW_BOARD_TOKEN" boardToken $
    published gh start (Just finalFile{finalBoard = Just ReviewPosted})

-- | What publish.json holds after a publish of run 7 that did not stop with
-- an error: these writes, and these words on the Status.
wrote :: [Text] -> Text -> PublishRecord
wrote writes boardText =
  PublishRecord
    { publishIssue = 7
    , publishRun = 7
    , publishDryRun = False
    , publishWrites = writes
    , publishBoard = boardText
    , publishError = Nothing
    }

-- | Whether publish.json says that the publish stopped with an error in
-- these words.
stoppedWith :: Text -> PublishRecord -> Bool
stoppedWith why record = maybe False (why `T.isInfixOf`) (publishError record)

-- | Expects a publish whose publish.json lists no write and says that it
-- stopped with an error in these words.
shouldWriteNothing :: IO PublishRecord -> Text -> Expectation
shouldWriteNothing publishing why = do
  record <- publishing
  publishWrites record `shouldBe` []
  record `shouldSatisfy` stoppedWith why

-- | Expects the writer's start to stop with an error on this start.json.
startRefused :: GitHub -> StartArtifact -> Expectation
startRefused gh startFile = inRun startFile Nothing (writeStart gh) `shouldThrow` isUserError

-- | Run a writer command in a run folder of its own, which holds this
-- start.json and, when one is given, this final.json, in the environment
-- of the writer's job: the Fund's repository, the App's slug and each
-- file's digest.
inRun :: StartArtifact -> Maybe FinalArtifact -> (FilePath -> IO a) -> IO a
inRun startFile finalFile command =
  withSystemTempDirectory "dfreview-write" $ \dir -> do
    startDigest <- writeArtifact dir Start startFile
    finalDigest <- traverse (writeArtifact dir Final) finalFile
    let variables =
          [ ("GITHUB_ACTIONS", "")
          , ("GITHUB_REPOSITORY", "canton-foundation/canton-dev-fund")
          , ("DFREVIEW_APP_SLUG", "dev-fund-reviewer")
          , ("DFREVIEW_DIGEST_START", T.unpack startDigest)
          , ("DFREVIEW_DIGEST_FINAL", maybe "" T.unpack finalDigest)
          ]
    withVariables variables (command dir)
