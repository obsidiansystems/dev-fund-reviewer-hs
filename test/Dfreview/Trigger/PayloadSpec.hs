-- | The GitHub event payloads the routing reads, as the payload gives them.
module Dfreview.Trigger.PayloadSpec
  ( spec
    -- ^ One example for each payload of the events workflow.
  ) where

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Trigger.Event (Edit (..), Event (..), Sender (..))
import Dfreview.Trigger.Payload (readEvent)
import System.FilePath ((</>))
import Test.Hspec

-- | The fixture folder of the payloads.
fixturePath :: FilePath -> FilePath
fixturePath file = "test/fixtures/events" </> file

-- | A payload read with the event name GitHub gives its workflow.
readFixture :: FilePath -> Text -> IO (Either Text (Maybe Event))
readFixture = readFixtureAs id

-- | The same payload after a change to its value.
readFixtureAs :: (Aeson.Value -> Aeson.Value) -> FilePath -> Text -> IO (Either Text (Maybe Event))
readFixtureAs change file event = do
  bytes <- BL.readFile (fixturePath file)
  pure $ case Aeson.eitherDecode bytes of
    Left message -> Left (T.pack message)
    Right value -> readEvent event (change value)

-- | The payload as another account sent it: only the sender's login differs.
sentBy :: Text -> Aeson.Value -> Aeson.Value
sentBy login (Aeson.Object payload) = case KeyMap.lookup "sender" payload of
  Just (Aeson.Object sender) ->
    Aeson.Object (KeyMap.insert "sender" (Aeson.Object (KeyMap.insert "login" (Aeson.String login) sender)) payload)
  _ -> Aeson.Object payload
sentBy _ other = other

-- | The report comment's body is long, so its length and start are compared.
longText :: Text -> IO ()
longText body = do
  T.length body `shouldBe` expectedLength
  T.take (T.length prefix) body `shouldBe` prefix
  where
    expectedLength = 610
    prefix = "## Milestone 1 delivery"

-- | The edited report's body is long, so its length and start are compared.
longEditedText :: Text -> IO ()
longEditedText body = do
  T.length body `shouldBe` expectedLength
  T.take (T.length prefix) body `shouldBe` prefix
  where
    expectedLength = 716
    prefix = "## Milestone 1 delivery"

-- | The edited issue's body is long, so its length and start are compared.
longIssueText :: Text -> IO ()
longIssueText body = do
  T.length body `shouldBe` expectedLength
  T.take (T.length prefix) body `shouldBe` prefix
  where
    expectedLength = 300
    prefix = "## Milestone 2: Wallet adapter"

spec :: Spec
spec = describe "the payloads of the events workflow" $ do
  it "reads a comment git-vote creates on a milestone issue" $ do
    result <- readFixture "issue_comment.created.git-vote.json" "issue_comment"
    result
      `shouldBe` Right
        ( Just
            ( CommentCreated
                90001
                7000000007
                "## Vote created\n\n**@dave-staff** has called for a vote on `Milestone 1` (#90001)."
                (Sender "git-vote[bot]" True)
            )
        )

  it "reads nothing from a comment on a pull request, also when it is a command" $ do
    result <- readFixture "issue_comment.created.pull_request.json" "issue_comment"
    result `shouldBe` Right Nothing

  it "reads a delivery report comment" $ do
    result <- readFixture "issue_comment.created.report.json" "issue_comment"
    case result of
      Right (Just (CommentCreated n cid body sender)) -> do
        n `shouldBe` 90001
        cid `shouldBe` 7000000003
        sender `shouldBe` Sender "bob-dev" False
        longText body
      other -> expectationFailure ("unexpected event: " <> show other)

  it "reads a bare verify command" $ do
    result <- readFixture "issue_comment.created.verify.json" "issue_comment"
    result `shouldBe` Right (Just (CommentCreated 90001 7000000005 "/verify" (Sender "carol-sig" False)))

  it "reads a wrong command with its following text" $ do
    result <- readFixture "issue_comment.created.wrong.json" "issue_comment"
    result
      `shouldBe` Right
        ( Just
            ( CommentCreated
                90001
                7000000006
                "/wrong a1b2c3 the release tag exists\n\nIt was pushed an hour later."
                (Sender "carol-sig" False)
            )
        )

  it "reads an edited report whose text changed" $ do
    -- A third evidence point (v1.2.1 fixes the reconnect bug) was appended.
    result <- readFixture "issue_comment.edited.report.json" "issue_comment"
    case result of
      Right (Just (CommentEdited n cid edit)) -> do
        n `shouldBe` 90001
        cid `shouldBe` 7000000003
        editBy edit `shouldBe` Sender "bob-dev" False
        editAuthor edit `shouldBe` "bob-dev"
        editChanged edit `shouldBe` True
        longEditedText (editBody edit)
      other -> expectationFailure ("unexpected event: " <> show other)

  it "takes an edited comment's author from the comment, whoever edited it" $ do
    result <- readFixtureAs (sentBy "carol-staff") "issue_comment.edited.report.json" "issue_comment"
    case result of
      Right (Just (CommentEdited _ _ edit)) -> do
        editBy edit `shouldBe` Sender "carol-staff" False
        editAuthor edit `shouldBe` "bob-dev"
      other -> expectationFailure ("unexpected event: " <> show other)

  it "reads an edited issue whose text changed" $ do
    -- A demo video link was appended to the evidence list.
    result <- readFixture "issues.edited.body-report.json" "issues"
    case result of
      Right (Just (IssueEdited n edit)) -> do
        n `shouldBe` 90002
        editBy edit `shouldBe` Sender "alice-dev" False
        editAuthor edit `shouldBe` "alice-dev"
        editChanged edit `shouldBe` True
        longIssueText (editBody edit)
      other -> expectationFailure ("unexpected event: " <> show other)

  it "takes an edited issue's author from the issue, whoever edited it" $ do
    result <- readFixtureAs (sentBy "carol-staff") "issues.edited.body-report.json" "issues"
    case result of
      Right (Just (IssueEdited _ edit)) -> do
        editBy edit `shouldBe` Sender "carol-staff" False
        editAuthor edit `shouldBe` "alice-dev"
      other -> expectationFailure ("unexpected event: " <> show other)

  it "reads a labeled issue" $ do
    result <- readFixture "issues.labeled.json" "issues"
    result `shouldBe` Right (Just (IssueLabeled 90001 "carol-sig" "dfreview/run"))

  it "reads the daily schedule" $ do
    result <- readFixture "schedule.json" "schedule"
    result `shouldBe` Right (Just Daily)

  it "reads nothing from a workflow dispatch payload" $ do
    -- eventOf has no workflow_dispatch case and the payload carries no
    -- issue; the dispatch is not read from this payload at all.
    result <- readFixture "workflow_dispatch.json" "workflow_dispatch"
    result `shouldBe` Right Nothing
