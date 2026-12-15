-- | The few REST calls the writer makes, and nothing else. The writer holds
-- the App's token, so its calls are fixed and it never lists or chooses a
-- repository from what it read: every path is built from the Fund's
-- repository and an issue or comment id.
module Dfreview.Write.GitHub
  ( comment
  , comments
  , createComment
  , editComment
  , react
  ) where

import Control.Monad (void)
import Data.Aeson (Value, object, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.GitHub (Comment, GhError, GitHub, getComments, ghGet, ghPatch, ghPost, HasGithubRead, HasGithubWrite)

-- | One comment by its id.
comment :: forall m. (HasGithubRead m) => GitHub -> Int -> m (Either GhError Comment)
comment gh ident = ghGet gh ("repos/" <> fundRepo <> "/issues/comments/" <> T.pack (show ident))

-- | Every comment of an issue.
comments :: forall m. (HasGithubRead m) => GitHub -> Int -> m (Either GhError [Comment])
comments gh issue = getComments gh fundRepo issue

-- | Post a comment on an issue.
createComment :: forall m. (HasGithubWrite m) => GitHub -> Int -> Text -> m (Either GhError Comment)
createComment gh issue body =
  ghPost gh ("repos/" <> fundRepo <> "/issues/" <> T.pack (show issue) <> "/comments") (object ["body" .= body])

-- | Replace the body of a comment.
editComment :: forall m. (HasGithubWrite m) => GitHub -> Int -> Text -> m (Either GhError Comment)
editComment gh ident body =
  ghPatch gh ("repos/" <> fundRepo <> "/issues/comments/" <> T.pack (show ident)) (object ["body" .= body])

-- | Add a reaction to a comment: @+1@, @eyes@, @confused@ or @rocket@.
react :: forall m. (Monad m, HasGithubWrite m) => GitHub -> Int -> Text -> m (Either GhError ())
react gh ident content = do
  answer <- ghPost gh ("repos/" <> fundRepo <> "/issues/comments/" <> T.pack (show ident) <> "/reactions") (object ["content" .= content]) :: m (Either GhError Value)
  pure (void answer)
