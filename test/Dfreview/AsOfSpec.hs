module Dfreview.AsOfSpec (spec) where

import Data.Aeson (Value, object, (.=))
import Data.Maybe (isJust)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.AsOf (IssueEdits (..), Rename (..), Revision (..), bodyAt, bodyEditedAt, commentsAt, issueAsOf, itemsAt, lastEditAt, revisionAt, splitAtCutoff, titleAt)
import Dfreview.GitHub (Comment (..), Issue (..))
import Dfreview.StandIn (answering, errorStarting, unreadable)
import Test.Hspec

-- | A test time on a fixed day.
at :: Int -> Int -> UTCTime
at dayOfMonth hour = UTCTime (fromGregorian 2026 1 dayOfMonth) (fromIntegral hour * 3600)

comment :: Int -> UTCTime -> UTCTime -> Comment
comment ident created updated =
  Comment
    { commentId = ident
    , commentAuthor = "acme"
    , commentBody = "A comment."
    , commentCreatedAt = created
    , commentUpdatedAt = updated
    , commentUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/1#issuecomment-" <> T.pack (show ident)
    , commentNodeId = "IC_" <> T.pack (show ident)
    }

revision :: UTCTime -> Maybe UTCTime -> T.Text -> Revision
revision editedAt deleted text =
  Revision{revisionEditedAt = editedAt, revisionDeleted = isJust deleted, revisionText = Just text}

spec :: Spec
spec = describe "Dfreview.AsOf" $ do
  describe "splitAtCutoff" $
    it "drops comments created after the cutoff and separates those edited after it" $ do
      let untouched = comment 1 (at 4 10) (at 4 10)
          edited = comment 2 (at 4 11) (at 7 10)
          later = comment 3 (at 9 10) (at 9 10)
          (unedited, editedAfter) = splitAtCutoff (at 5 12) [untouched, edited, later]
      map commentId unedited `shouldBe` [1]
      map commentId editedAfter `shouldBe` [2]

  describe "commentsAt" $ do
    let cutoff = at 5 12
        untouched = comment 1 (at 4 10) (at 4 10)
        edited = comment 2 (at 4 9) (at 7 10)
        unread = comment 3 (at 4 11) (at 7 10)
        tooNew = comment 4 (at 4 12) (at 7 10)
        revisions = [revision (at 4 9) Nothing "as posted", revision (at 7 10) Nothing "edited after the cutoff"]
    it "reads an edited comment at its revision by the cutoff, last changed then, among the others in the order they were posted" $
      commentsAt cutoff [untouched] [(edited, Right revisions)]
        `shouldBe` ([edited{commentBody = "as posted", commentUpdatedAt = at 4 9}, untouched], [])

    it "leaves out a comment whose revisions could not be read, or with none as old as the cutoff, and says so" $ do
      commentsAt cutoff [untouched] [(unread, Left "the comment has no GraphQL id")]
        `shouldBe` ([untouched], ["1 comment edited after the cutoff was left out, because its text at the cutoff could not be read."])
      commentsAt cutoff [] [(unread, Left "too many revision pages"), (tooNew, Right [revision (at 7 10) Nothing "later"])]
        `shouldBe` ([], ["2 comments edited after the cutoff were left out, because their text at the cutoff could not be read."])

  describe "itemsAt" $ do
    let came = [Just (at 4 10), Just (at 5 12), Just (at 7 10), Nothing]
    it "leaves out what came after the cutoff, and keeps what came by then or gives no time" $
      itemsAt (Just (at 5 12)) id came `shouldBe` [Just (at 4 10), Just (at 5 12), Nothing]

    it "keeps every item without a cutoff" $
      itemsAt Nothing id came `shouldBe` came

  describe "revisionAt" $ do
    let revisions =
          [ revision (at 4 10) Nothing "as posted"
          , revision (at 5 10) Nothing "edited before the cutoff"
          , revision (at 7 10) Nothing "edited after the cutoff"
          ]
    it "reads the last revision made by the cutoff, and when it was made" $
      revisionAt (at 5 12) revisions `shouldBe` Just (at 5 10, "edited before the cutoff")

    it "reads nothing when that revision was deleted from the history" $
      revisionAt (at 5 12) (take 1 revisions <> [revision (at 5 10) (Just (at 8 10)) "hidden"]) `shouldBe` Nothing

    it "reads nothing when no revision is as old as the cutoff" $
      revisionAt (at 3 12) revisions `shouldBe` Nothing

  describe "titleAt" $ do
    let rename when previous = Rename{renameAt = when, renamePrevious = previous}
        renamed = edits{editsRenames = [rename (at 2 10) "Milestone 1", rename (at 7 10) "Milestone 2: delivery", rename (at 9 10) "Milestone 2: accepted"]}
    it "reads the title that the first rename after the cutoff replaced" $
      titleAt (at 5 12) "Milestone 2: paid" renamed `shouldBe` Just "Milestone 2: delivery"
    it "reads today's title when nothing renamed the issue since" $
      titleAt (at 10 12) "Milestone 2: paid" renamed `shouldBe` Just "Milestone 2: paid"
    it "reads nothing when there may be renames that were not read" $
      titleAt (at 10 12) "Milestone 2: paid" renamed{editsMoreRenames = True} `shouldBe` Nothing

  describe "bodyAt" $ do
    let edited =
          edits
            { editsLastEditedAt = Just (at 7 10)
            , editsRevisions = [revision (at 4 10) Nothing "as opened", revision (at 7 10) Nothing "with the verdict"]
            }
    it "reads today's body when it was not edited after the cutoff" $ do
      bodyAt (at 5 12) "today" edits `shouldBe` Just "today"
      bodyAt (at 8 12) "today" edited `shouldBe` Just "today"
    it "reads the body's last revision by the cutoff when it was edited since" $
      bodyAt (at 5 12) "today" edited `shouldBe` Just "as opened"
    it "reads nothing when the revisions were not all read" $
      bodyAt (at 5 12) "today" edited{editsMoreRevisions = True} `shouldBe` Nothing

  describe "lastEditAt" $ do
    let edited =
          edits
            { editsLastEditedAt = Just (at 7 10)
            , editsRevisions = [revision (at 4 10) Nothing "as opened", revision (at 5 10) Nothing "with the report", revision (at 7 10) Nothing "with the verdict"]
            }
    it "takes the time of the revision read at the cutoff, not that of a later edit" $
      lastEditAt (Just (at 6 12)) edited `shouldBe` Just (at 5 10)
    it "takes the last edit when it was made by the cutoff" $
      lastEditAt (Just (at 8 12)) edited `shouldBe` Just (at 7 10)
    it "takes the last edit without a cutoff, and nothing for a body that was never edited" $
      map (lastEditAt Nothing) [edited, edits] `shouldBe` [Just (at 7 10), Nothing]
    it "takes nothing when no revision is as old as the cutoff" $
      lastEditAt (Just (at 3 12)) edited `shouldBe` Nothing
    it "takes nothing when the revisions were not all read" $
      lastEditAt (Just (at 6 12)) edited{editsMoreRevisions = True} `shouldBe` Nothing

  describe "bodyEditedAt" $
    it "takes the issue's last change, cut at the cutoff, when GitHub's record of the edits cannot be read" $ do
      gh <- unreadable
      bodyEditedAt gh Nothing issue `shouldReturn` Just (at 9 10)
      bodyEditedAt gh (Just (at 5 12)) issue `shouldReturn` Just (at 5 12)

  describe "issueAsOf" $ do
    it "gives the title and the body the issue had at the cutoff, and the issue as it is without one" $ do
      (gh, _) <- answering (const (200, history))
      issueAsOf gh (Just (at 5 12)) issue `shouldReturn` (issue{issueTitle = "Milestone 1", issueBody = "As opened."}, [])
      issueAsOf gh Nothing issue `shouldReturn` (issue, [])
    it "fails for an issue opened after the cutoff" $ do
      gh <- unreadable
      issueAsOf gh (Just (at 3 12)) issue `shouldThrow` errorStarting "issue #1 was opened after the cutoff"
    it "fails when the issue's edit history cannot be read" $ do
      gh <- unreadable
      issueAsOf gh (Just (at 5 12)) issue `shouldThrow` errorStarting "the edits of issue #1 could not be read"

-- | An issue that was never edited or renamed.
edits :: IssueEdits
edits =
  IssueEdits
    { editsLastEditedAt = Nothing
    , editsRevisions = []
    , editsMoreRevisions = False
    , editsRenames = []
    , editsMoreRenames = False
    }

-- | What GitHub answers about the edits of an issue whose body and title
-- were changed on the seventh.
history :: Value
history = object ["data" .= object ["repository" .= object ["issue" .= changed]]]
  where
    changed =
      object
        [ "lastEditedAt" .= at 7 10
        , "userContentEdits" .= page [object ["editedAt" .= at 4 10, "diff" .= ("As opened." :: T.Text)]]
        , "timelineItems" .= page [object ["createdAt" .= at 7 10, "previousTitle" .= ("Milestone 1" :: T.Text)]]
        ]
    page nodes = object ["pageInfo" .= object ["hasNextPage" .= False], "nodes" .= (nodes :: [Value])]

-- | An issue opened on the fourth and last changed on the ninth.
issue :: Issue
issue =
  Issue
    { issueNumber = 1
    , issueTitle = "Milestone 2"
    , issueBody = "The report."
    , issueOpen = True
    , issueAuthor = "acme"
    , issueLabels = []
    , issueAssignees = []
    , issueIsPull = False
    , issueCreatedAt = at 4 10
    , issueUpdatedAt = at 9 10
    , issueClosedAt = Nothing
    , issueUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/1"
    }
