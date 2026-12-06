-- | The comments of an issue as they read at a cutoff, for a review of a
-- past delivery (eval/METHOD.md section 7). GitHub returns today's text,
-- so a comment edited after the cutoff is read at its last revision by
-- then, from GraphQL's @userContentEdits@. A comment whose revision cannot
-- be read is left out, never read as it is today.
module Dfreview.AsOf
  ( asOfCutoff
  , Revision (..)
  , revisionAt
  , splitAtCutoff
  ) where

import Data.Aeson (FromJSON (..), object, withObject, (.:), (.:?), (.=))
import Data.List (sortOn)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.GitHub (Comment (..), GitHub, describeError, ghGraphql)
import Dfreview.Text (plural)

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
splitAtCutoff cutoff comments = (filter (not . editedAfter) kept, filter editedAfter kept)
  where
    kept = [c | c <- comments, commentCreatedAt c <= cutoff]
    editedAfter c = commentUpdatedAt c > cutoff

-- | The text of the last revision made at or before the cutoff, or
-- 'Nothing' when there is none or its text was deleted.
revisionAt :: UTCTime -> [Revision] -> Maybe Text
revisionAt cutoff revisions = case reverse (sortOn revisionEditedAt [r | r <- revisions, revisionEditedAt r <= cutoff]) of
  (latest : _) | not (revisionDeleted latest) -> revisionText latest
  _ -> Nothing

-- | The comments as the review sees them under a cutoff, in their order,
-- and a note for each comment left out because its text at the cutoff
-- could not be read. Without a cutoff, all comments as they are.
asOfCutoff :: GitHub -> Maybe UTCTime -> [Comment] -> IO ([Comment], [Text])
asOfCutoff _ Nothing comments = pure (comments, [])
asOfCutoff gh (Just cutoff) comments = do
  let (unedited, edited) = splitAtCutoff cutoff comments
  revised <- mapM (\c -> (,) c <$> commentRevisions gh c) edited
  let readBack = [c {commentBody = text} | (c, Right revisions) <- revised, Just text <- [revisionAt cutoff revisions]]
      missing = length edited - length readBack
      kept = sortOn commentCreatedAt (unedited <> readBack)
      note =
        [ plural missing "comment"
            <> " edited after the cutoff "
            <> (if missing == 1 then "was" else "were")
            <> " left out, because "
            <> (if missing == 1 then "its" else "their")
            <> " text at the cutoff could not be read."
        | missing > 0
        ]
  pure (kept, note)

-- | Every revision GitHub keeps of a comment, at most ten pages of them.
commentRevisions :: GitHub -> Comment -> IO (Either Text [Revision])
commentRevisions gh comment
  | T.null (commentNodeId comment) = pure (Left "the comment has no GraphQL id")
  | otherwise = go (10 :: Int) Nothing []
  where
    go 0 _ found = pure (Right found)
    go pages after found = do
      answer <- ghGraphql gh revisionsQuery (object ["id" .= commentNodeId comment, "after" .= after])
      case answer of
        Left err -> pure (Left (describeError err))
        Right (RevisionPage revisions next) -> case next of
          Just cursor -> go (pages - 1) (Just cursor) (found <> revisions)
          Nothing -> pure (Right (found <> revisions))

revisionsQuery :: Text
revisionsQuery =
  "query($id: ID!, $after: String) { node(id: $id) { ... on IssueComment { userContentEdits(first: 100, after: $after) { pageInfo { hasNextPage endCursor } nodes { editedAt deletedAt diff } } } } }"

-- | One page of revisions, and the cursor of the next page when there is one.
data RevisionPage = RevisionPage [Revision] (Maybe Text)

instance FromJSON RevisionPage where
  parseJSON = withObject "revisions" $ \o -> do
    node <- o .: "node"
    edits <- node .: "userContentEdits"
    pageInfo <- edits .: "pageInfo"
    more <- pageInfo .: "hasNextPage"
    cursor <- pageInfo .:? "endCursor"
    revisions <- edits .: "nodes" >>= mapM revision
    pure (RevisionPage revisions (if more then cursor else Nothing))
    where
      revision = withObject "revision" $ \r -> do
        at <- r .: "editedAt"
        deletedAt <- r .:? "deletedAt"
        text <- r .:? "diff"
        pure
          Revision
            { revisionEditedAt = at
            , revisionDeleted = isJust (deletedAt :: Maybe UTCTime)
            , revisionText = T.replace "\r\n" "\n" <$> text
            }
