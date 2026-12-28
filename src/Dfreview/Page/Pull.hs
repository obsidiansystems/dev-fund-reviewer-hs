-- | The files that a pull request changes. GitHub's page of a pull request
-- names them only to a reader with scripts, so GitHub's API is asked for them.
module Dfreview.Page.Pull (withPullFiles) where

import Data.Aeson (FromJSON (..), Value (..), withObject, (.:))
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Url (LinkKind (..), classifyLink)
import Dfreview.GitHub (GitHub, Pull (..), PullState (..), getPull, ghGet, logUnread, pullPath)
import Dfreview.Regex (Regex, matches, regex)
import Dfreview.Spec.Proposal.File (PullFile (..))
import Dfreview.Text (plural)

-- | A page, by the address that answered and its text, where the text of a
-- pull request's page starts with the files that the pull request changes.
-- When GitHub does not give them, the page stays as it is, and a line in the
-- job's log says why.
withPullFiles :: GitHub -> (Text, Text) -> IO (Text, Text)
withPullFiles gh page@(address, text) =
  -- a link to one comment opens the page of the whole pull request
  case classifyLink (T.takeWhile (/= '#') address) of
    LinkPull repo number | not (matches someCommits address) -> do
      pull <- getPull gh repo number
      -- the first hundred alone, so that the page's own text keeps room in
      -- what the model is shown
      files <- ghGet gh (pullPath repo number <> "/files?per_page=100")
      case fileLines <$> pull <*> files of
        Left err -> page <$ logUnread ("the files that " <> address <> " changes") "its page is read without them" err
        Right found -> pure (address, T.unlines found <> "\n" <> text)
    _ -> pure page

-- | The address of a page that shows only one or some commits of a pull
-- request. Such a page stays as it is, since these may change only some of
-- the files.
someCommits :: Regex
someCommits = regex "/pull/\\d+/\\w+/\\w"

-- | These files of a pull request, and how many more it changes, in GitHub's
-- words, since a claim may quote them. The page is read again before the
-- comment is written, and a quote must still be there. A push to an open
-- pull request changes how many lines a file gains and loses, so those
-- counts are given only once it is merged or closed.
fileLines :: Pull -> [ChangedFile] -> [Text]
fileLines pull files = "Files changed" : map line files <> [plural left "more file" | left > 0]
  where
    left = pullChangedFiles pull - length files
    line changed = T.intercalate ", " (change (changedFile changed) : counts changed)
    change file = pullFilePath file <> ": " <> pullFileStatus file
    counts changed
      | pullState pull == PullOpen = []
      | otherwise = [plural (changedAdditions changed) "addition", plural (changedDeletions changed) "deletion"]

-- | A file that a pull request changes, and by how many lines.
data ChangedFile = ChangedFile
  { changedFile :: PullFile
  -- ^ Its path and GitHub's word for the change.
  , changedAdditions :: Int
  -- ^ How many lines it gains.
  , changedDeletions :: Int
  -- ^ How many lines it loses.
  }

instance FromJSON ChangedFile where
  parseJSON = withObject "changed file" $ \o -> do
    additions <- o .: "additions"
    deletions <- o .: "deletions"
    file <- parseJSON (Object o)
    pure ChangedFile{changedFile = file, changedAdditions = additions, changedDeletions = deletions}
