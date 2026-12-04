-- | STUB
module Dfreview.Workspace
  ( Workspace, openWorkspace, workspaceFiles, workspaceRead, workspaceSearch, workspaceProblems, Hit (..)
  ) where

import Data.Text (Text)
import Dfreview.Http (Http)
import Dfreview.Types.Milestone (Target)

-- | The delivered repositories, each unpacked on disk at its delivered commit.
data Workspace = Workspace

-- | Download each target's archive into a folder, once.
openWorkspace :: Http -> FilePath -> [Target] -> IO Workspace
openWorkspace = error "stub"

-- | The paths of a delivered repository; 'Nothing' for a repository that is not delivered or could not be read.
workspaceFiles :: Workspace -> Text -> Maybe [FilePath]
workspaceFiles = error "stub"

-- | A text file of a delivered repository, up to 1 MB.
workspaceRead :: Workspace -> Text -> FilePath -> IO (Maybe Text)
workspaceRead = error "stub"

data Hit = Hit {hitPath :: FilePath, hitLine :: Int, hitText :: Text}
  deriving stock (Eq, Show)

-- | Every line of a repository's text files that holds the words, without case; at most 200 hits.
workspaceSearch :: Workspace -> Text -> Text -> IO [Hit]
workspaceSearch = error "stub"

-- | Repositories that could not be read, each with why.
workspaceProblems :: Workspace -> [(Text, Text)]
workspaceProblems = error "stub"
