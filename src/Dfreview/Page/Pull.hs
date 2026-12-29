-- | The files that change in a pull request, or from one version of a
-- repository to another. GitHub's pages of the two name them only to a reader
-- with scripts, so GitHub's API is asked for them.
module Dfreview.Page.Pull
  ( withChangedFiles
  , Comparison (..)
  , comparisonLines
  , Commit (..)
  ) where

import Data.Aeson (FromJSON (..), Value (..), withObject, (.:))
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Url (LinkKind (..), classifyLink)
import Dfreview.GitHub (GitHub, Pull (..), PullState (..), comparisonPath, getPull, ghGet, logUnread, pullPath)
import Dfreview.Http (escapedPath)
import Dfreview.Regex (Regex, matches, regex)
import Dfreview.Spec.Proposal.File (PullFile (..))
import Dfreview.Text (firstLine, plural)

-- | A page, by the address that answered and its text, where the text of a
-- pull request's page starts with the files that the pull request changes,
-- and that of a comparison with the files and the commits that differ
-- between its two versions. When GitHub does not give them, the page stays
-- as it is, and a line in the job's log says why.
withChangedFiles :: GitHub -> (Text, Text) -> IO (Text, Text)
withChangedFiles gh page@(address, text) =
  -- a link to one comment opens the page of the whole pull request
  case classifyLink (T.takeWhile (/= '#') address) of
    LinkPull repo number | not (matches someCommits address) -> do
      pull <- getPull gh repo number
      -- the first hundred alone, so that the page's own text keeps room in
      -- the first part that the model is shown
      files <- ghGet gh (pullPath repo number <> "/files?per_page=100")
      startingWith (pullLines <$> pull <*> files)
    LinkCompare repo versions -> do
      -- every file that GitHub lists, since a claim may quote any line of the
      -- list that the model got from list_changes
      comparison <- ghGet gh (comparisonPath repo (escapedPath versions))
      startingWith (comparisonLines <$> comparison)
    _ -> pure page
  where
    startingWith = \case
      Left err -> page <$ logUnread ("the files that change at " <> address) "its page is read without them" err
      Right found -> pure (address, T.unlines found <> "\n" <> text)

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
pullLines :: Pull -> [ChangedFile] -> [Text]
pullLines pull files = filesHeading : map line files <> [plural left "more file" | left > 0]
  where
    left = pullChangedFiles pull - length files
    line = if pullState pull == PullOpen then changeOf else countedChange

-- | The files that differ between two versions, each with its counts of
-- lines, and the commits that only the second version has, the oldest first,
-- after how many older ones GitHub does not list. A commit is named by the
-- start of its hash, by which GitHub opens its page.
comparisonLines :: Comparison -> [Text]
comparisonLines comparison =
  filesHeading
    : map countedChange (comparedFiles comparison)
      <> ["", "Commits"]
      <> [plural left "older commit" | left > 0]
      <> map line commits
  where
    commits = comparedCommits comparison
    left = comparedCommitCount comparison - length commits
    line commit = T.take 12 (commitSha commit) <> " " <> commitSubject commit

-- | GitHub's heading for the files that change.
filesHeading :: Text
filesHeading = "Files changed"

-- | A file's path and GitHub's word for its change: @README.md: modified@.
changeOf :: ChangedFile -> Text
changeOf changed = pullFilePath file <> ": " <> pullFileStatus file
  where
    file = changedFile changed

-- | A file's change with the number of lines it gains and loses.
countedChange :: ChangedFile -> Text
countedChange changed =
  T.intercalate ", " [changeOf changed, plural (changedAdditions changed) "addition", plural (changedDeletions changed) "deletion"]

-- | A file that a pull request or a comparison changes, and by how many lines.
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

-- | GitHub's comparison of two versions of a repository.
data Comparison = Comparison
  { comparedFiles :: [ChangedFile]
  -- ^ The files that differ. GitHub lists at most 300.
  , comparedCommits :: [Commit]
  -- ^ The commits that only the second version has, the oldest first. Of more
  -- than 250 GitHub lists the newest 250.
  , comparedCommitCount :: Int
  -- ^ How many commits only the second version has.
  }

instance FromJSON Comparison where
  parseJSON = withObject "comparison" $ \o -> do
    files <- o .: "files"
    commits <- o .: "commits"
    count <- o .: "total_commits"
    pure Comparison{comparedFiles = files, comparedCommits = commits, comparedCommitCount = count}

-- | A commit, as GitHub lists it in a comparison or in a history.
data Commit = Commit
  { commitSha :: Text
  -- ^ Its full hash.
  , commitSubject :: Text
  -- ^ The first line of its message, which often names its pull request.
  }

instance FromJSON Commit where
  parseJSON = withObject "listed commit" $ \o -> do
    sha <- o .: "sha"
    message <- o .: "commit" >>= (.: "message")
    pure Commit{commitSha = sha, commitSubject = firstLine message}
