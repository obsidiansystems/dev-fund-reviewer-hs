-- | An issue and its comments as they read at a cutoff, for a review of a
-- past delivery (eval/METHOD.md section 6). GitHub returns today's text,
-- so a body or comment edited after the cutoff is read at its last
-- revision by then, from GraphQL's @userContentEdits@, and the title is
-- the one the issue had then. A text whose revision cannot be read is
-- left out, never read as it is today. A text read at a revision was last
-- edited then. The last edit of a body that is the delivery report is read
-- from GraphQL without a cutoff too, since the issue's own last change
-- moves with every comment. A package version or a release that was
-- published after the cutoff is left out ('itemsAt').
module Dfreview.AsOf
  ( asOfCutoff
  , commentsAt
  , issueAsOf
  , bodyEditedAt
  , Revision (..)
  , Rename (..)
  , IssueEdits (..)
  , revisionAt
  , splitAtCutoff
  , titleAt
  , bodyAt
  , lastEditAt
  , itemsAt
  ) where

import Data.Aeson (FromJSON (..), Value, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.List (partition, sortOn)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Config (fundRepo)
import Dfreview.GitHub (Comment (..), GhError, GitHub, Issue (..), describeError, failRead, ghGraphql, logUnread)
import Dfreview.Text (plural, showText, wasWere)

-- | One revision of a comment, as GraphQL lists it. The first is the text
-- as posted. A revision deleted from the history has no text.
data Revision = Revision
  { revisionEditedAt :: UTCTime
  , revisionDeleted :: Bool
  , revisionText :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | The comments created at or before the cutoff, as two lists: those not
-- edited since, and those edited after it.
splitAtCutoff :: UTCTime -> [Comment] -> ([Comment], [Comment])
splitAtCutoff cutoff comments = partition (not . editedAfter) kept
  where
    kept = filter (\c -> commentCreatedAt c <= cutoff) comments
    editedAfter c = commentUpdatedAt c > cutoff

-- | The items of a list that were there at the cutoff: those that came by
-- then, and those that give no time. Without a cutoff, all of them.
itemsAt :: Maybe UTCTime -> (a -> Maybe UTCTime) -> [a] -> [a]
itemsAt Nothing _ = id
itemsAt (Just cutoff) cameAt = filter (maybe True (<= cutoff) . cameAt)

-- | When the last revision made at or before the cutoff was made, and its
-- text; 'Nothing' when there is none or its text was deleted.
revisionAt :: UTCTime -> [Revision] -> Maybe (UTCTime, Text)
revisionAt cutoff revisions = case sortOn (Down . revisionEditedAt) eligible of
  (latest : _) | not (revisionDeleted latest) -> (,) (revisionEditedAt latest) <$> revisionText latest
  _ -> Nothing
  where
    eligible = filter (\r -> revisionEditedAt r <= cutoff) revisions

-- | The comments as the review sees them under a cutoff, in their order,
-- and a note for each comment left out because its text at the cutoff
-- could not be read. A comment read at a revision was last changed then.
-- Without a cutoff, all comments as they are. The IO around 'commentsAt'.
asOfCutoff :: GitHub -> Maybe UTCTime -> [Comment] -> IO ([Comment], [Text])
asOfCutoff _ Nothing comments = pure (comments, [])
asOfCutoff gh (Just cutoff) comments = do
  let (unedited, edited) = splitAtCutoff cutoff comments
  revised <- mapM (\c -> (,) c <$> commentRevisions gh c) edited
  pure (commentsAt cutoff unedited revised)

-- | The comments under a cutoff, from those not edited since and each
-- edited one with its revisions, or why they could not be read: every
-- comment that can be read at the cutoff, in the order they were posted,
-- and a note when any was left out.
commentsAt :: UTCTime -> [Comment] -> [(Comment, Either Text [Revision])] -> ([Comment], [Text])
commentsAt cutoff unedited revised = (sortOn commentCreatedAt (unedited <> readBack), [missingNote missing | missing > 0])
  where
    readBack = [c{commentBody = text, commentUpdatedAt = editedAt} | (c, Right revisions) <- revised, Just (editedAt, text) <- [revisionAt cutoff revisions]]
    missing = length revised - length readBack
    missingNote n =
      plural n "comment"
        <> " edited after the cutoff "
        <> wasWere n
        <> " left out, because "
        <> (if n == 1 then "its" else "their")
        <> " text at the cutoff could not be read."

-- | Every revision GitHub keeps of a comment, at most ten pages of them.
commentRevisions :: GitHub -> Comment -> IO (Either Text [Revision])
commentRevisions gh comment
  | T.null (commentNodeId comment) = pure (Left "the comment has no GraphQL id")
  | otherwise = go (10 :: Int) Nothing []
  where
    go 0 _ _ = pure (Left "too many revision pages")
    go pages after found = do
      answer <- ghGraphql gh revisionsQuery (object ["id" .= commentNodeId comment, "after" .= after])
      case answer of
        Left err -> pure (Left (describeError err))
        Right (RevisionPage revisions next) -> case next of
          Just cursor -> go (pages - 1) (Just cursor) (found <> revisions)
          Nothing -> pure (Right (found <> revisions))

revisionsQuery :: Text
revisionsQuery =
  T.unwords
    [ "query($id: ID!, $after: String) {"
    , "node(id: $id) {"
    , "... on IssueComment {"
    , "userContentEdits(first: 100, after: $after) {"
    , "pageInfo { hasNextPage endCursor }"
    , "nodes { editedAt deletedAt diff }"
    , "} } } }"
    ]

-- | One page of revisions, and the cursor of the next page when there is one.
data RevisionPage = RevisionPage [Revision] (Maybe Text)

instance FromJSON RevisionPage where
  parseJSON = withObject "revisions" $ \o -> do
    node <- o .: "node"
    edits <- node .: "userContentEdits"
    pageInfo <- edits .: "pageInfo"
    more <- pageInfo .: "hasNextPage"
    cursor <- pageInfo .:? "endCursor"
    revisions <- edits .: "nodes" >>= mapM parseRevision
    pure (RevisionPage revisions (if more then cursor else Nothing))

parseRevision :: Value -> Parser Revision
parseRevision = withObject "revision" $ \r ->
  Revision
    <$> r .: "editedAt"
    <*> (isJust <$> (r .:? "deletedAt" :: Parser (Maybe UTCTime)))
    <*> (fmap (T.replace "\r\n" "\n") <$> r .:? "diff")

-- | A change of an issue's title: when, and the title it replaced.
data Rename = Rename
  { renameAt :: UTCTime
  , renamePrevious :: Text
  }
  deriving stock (Eq, Show)

-- | What GitHub records of the changes to an issue's body and title.
data IssueEdits = IssueEdits
  { editsLastEditedAt :: Maybe UTCTime
  -- ^ when the body was last edited; 'Nothing' when it never was
  , editsRevisions :: [Revision]
  , editsMoreRevisions :: Bool
  -- ^ the body has more revisions than were read
  , editsRenames :: [Rename]
  , editsMoreRenames :: Bool
  -- ^ the title has more changes than were read
  }
  deriving stock (Eq, Show)

-- | The title an issue had at the cutoff: the one that the first rename
-- after the cutoff replaced, or today's title when there was none.
-- 'Nothing' when there may be renames that were not read.
titleAt :: UTCTime -> Text -> IssueEdits -> Maybe Text
titleAt cutoff today edits = case sortOn renameAt afterCutoff of
  (first : _) -> Just (renamePrevious first)
  []
    | editsMoreRenames edits -> Nothing
    | otherwise -> Just today
  where
    afterCutoff = filter (\r -> renameAt r > cutoff) (editsRenames edits)

-- | The body's last revision by the cutoff, for a body edited since: when it
-- was made, and its text. 'Nothing' when it cannot be read.
bodyRevisionAt :: UTCTime -> IssueEdits -> Maybe (UTCTime, Text)
bodyRevisionAt cutoff edits
  | editsMoreRevisions edits = Nothing
  | otherwise = revisionAt cutoff (editsRevisions edits)

-- | The body an issue had at the cutoff: today's when it was not edited
-- since, otherwise its last revision by then. 'Nothing' when that
-- revision cannot be read.
bodyAt :: UTCTime -> Text -> IssueEdits -> Maybe Text
bodyAt cutoff today edits = case editsLastEditedAt edits of
  Just edited
    | edited > cutoff -> snd <$> bodyRevisionAt cutoff edits
  _ -> Just today

-- | When the body was last edited, by the cutoff when there is one: the
-- last edit GitHub records if it was made by then, else the time of the
-- revision 'bodyAt' reads, which is when the body was posted if it was not
-- edited by then. 'Nothing' when it was never edited, or when that
-- revision cannot be read.
lastEditAt :: Maybe UTCTime -> IssueEdits -> Maybe UTCTime
lastEditAt cutoff edits = case (cutoff, editsLastEditedAt edits) of
  (Just at, Just edited)
    | edited > at -> fst <$> bodyRevisionAt at edits
  (_, edited) -> edited

splitRepo :: Text -> (Text, Text)
splitRepo r = case T.splitOn "/" r of
  [owner, name] -> (owner, name)
  _ -> error ("splitRepo: expected owner/name, got: " <> T.unpack r)

reviseIssue :: UTCTime -> Issue -> IssueEdits -> (Issue, [Text])
reviseIssue cutoff issue edits =
  ( issue
      { issueTitle = fromMaybe (issueTitle issue) title
      , issueBody = fromMaybe "" body
      }
  , [ "The issue's title is read as it is today, because its title at the cutoff could not be read."
    | isNothing title
    ]
      <> [ "The issue's body was edited after the cutoff and was left out, because its text at the cutoff could not be read."
         | isNothing body
         ]
  )
  where
    title = titleAt cutoff (issueTitle issue) edits
    body = bodyAt cutoff (issueBody issue) edits

-- | The issue as the review sees it under a cutoff, and a note for each
-- of its title and body that could not be read as it was then. A body
-- that cannot be read is left empty. Without a cutoff, the issue as it
-- is. Fails for an issue opened after the cutoff, and when its edit history
-- cannot be read.
issueAsOf :: GitHub -> Maybe UTCTime -> Issue -> IO (Issue, [Text])
issueAsOf _ Nothing issue = pure (issue, [])
issueAsOf gh (Just cutoff) issue
  | issueCreatedAt issue > cutoff =
      fail ("issue #" <> show (issueNumber issue) <> " was opened after the cutoff")
  | otherwise = do
      answer <- issueEdits gh issue
      reviseIssue cutoff issue <$> either (failRead (editsOf issue)) pure answer

-- | When the issue's body was last edited, as 'lastEditAt' reads GitHub's
-- record of its edits. When that cannot be read, the issue's last change
-- stands in, cut at the cutoff: it is never earlier than the last edit.
bodyEditedAt :: GitHub -> Maybe UTCTime -> Issue -> IO (Maybe UTCTime)
bodyEditedAt gh cutoff issue = do
  answer <- issueEdits gh issue
  case answer of
    Right edits -> pure (lastEditAt cutoff edits)
    Left err -> do
      logUnread (editsOf issue) "the issue's last change is taken for the last edit of its body" err
      pure (Just (maybe id min cutoff (issueUpdatedAt issue)))

-- | What GitHub records of the edits of an issue of the Fund's repository.
issueEdits :: GitHub -> Issue -> IO (Either GhError IssueEdits)
issueEdits gh issue = ghGraphql gh issueEditsQuery (object ["owner" .= owner, "name" .= repo, "number" .= issueNumber issue])
  where
    (owner, repo) = splitRepo fundRepo

-- | The edits of an issue, as an error and the log name them.
editsOf :: Issue -> Text
editsOf issue = "the edits of issue #" <> showText (issueNumber issue)

issueEditsQuery :: Text
issueEditsQuery =
  T.unwords
    [ "query($owner: String!, $name: String!, $number: Int!) {"
    , "repository(owner: $owner, name: $name) {"
    , "issue(number: $number) {"
    , "lastEditedAt"
    , "userContentEdits(first: 100) {"
    , "pageInfo { hasNextPage }"
    , "nodes { editedAt deletedAt diff }"
    , "}"
    , "timelineItems(itemTypes: [RENAMED_TITLE_EVENT], first: 100) {"
    , "pageInfo { hasNextPage }"
    , "nodes { ... on RenamedTitleEvent { createdAt previousTitle } }"
    , "} } } }"
    ]

instance FromJSON IssueEdits where
  parseJSON = withObject "issue edits" $ \o -> do
    issue <- o .: "repository" >>= (.: "issue")
    lastEdited <- issue .:? "lastEditedAt"
    edits <- issue .: "userContentEdits"
    moreRevisions <- edits .: "pageInfo" >>= (.: "hasNextPage")
    revisions <- edits .: "nodes" >>= mapM parseRevision
    timeline <- issue .: "timelineItems"
    moreRenames <- timeline .: "pageInfo" >>= (.: "hasNextPage")
    renames <- timeline .: "nodes" >>= mapM rename
    pure
      IssueEdits
        { editsLastEditedAt = lastEdited
        , editsRevisions = revisions
        , editsMoreRevisions = moreRevisions
        , editsRenames = renames
        , editsMoreRenames = moreRenames
        }
    where
      rename = withObject "rename" $ \r -> do
        at <- r .: "createdAt"
        previous <- r .: "previousTitle"
        pure Rename{renameAt = at, renamePrevious = previous}
