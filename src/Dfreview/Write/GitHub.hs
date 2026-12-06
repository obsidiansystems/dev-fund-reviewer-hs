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
import Dfreview.GitHub (Comment, GhError, GitHub, getComments, ghGet, ghPatch, ghPost)

-- | One comment by its id.
comment :: GitHub -> Int -> IO (Either GhError Comment)
comment gh ident = ghGet gh ("repos/" <> fundRepo <> "/issues/comments/" <> T.pack (show ident))

-- | Every comment of an issue.
comments :: GitHub -> Int -> IO (Either GhError [Comment])
comments gh issue = getComments gh fundRepo issue

-- | Post a comment on an issue.
createComment :: GitHub -> Int -> Text -> IO (Either GhError Comment)
createComment gh issue body =
  ghPost gh ("repos/" <> fundRepo <> "/issues/" <> T.pack (show issue) <> "/comments") (object ["body" .= body])

-- | Replace the body of a comment.
editComment :: GitHub -> Int -> Text -> IO (Either GhError Comment)
editComment gh ident body =
  ghPatch gh ("repos/" <> fundRepo <> "/issues/comments/" <> T.pack (show ident)) (object ["body" .= body])

-- | Add a reaction to a comment: @+1@, @eyes@, @confused@ or @rocket@.
react :: GitHub -> Int -> Text -> IO (Either GhError ())
react gh ident content = do
  answer <- ghPost gh ("repos/" <> fundRepo <> "/issues/comments/" <> T.pack (show ident) <> "/reactions") (object ["content" .= content]) :: IO (Either GhError Value)
  pure (void answer)
