-- | What every code check is given.
module Dfreview.Checks.Input (CheckInput (..), deliveredTrees, unreadRepos) where

import Data.Text (Text)
import Dfreview.Config.Limits (ReadLimits)
import Dfreview.Config.Rules (Rules)
import Dfreview.GitHub (GitHub)
import Dfreview.Http (Http)
import Dfreview.Types.Milestone (Context (..), Target (..))
import Dfreview.Workspace (Workspace, workspaceFiles)

data CheckInput = CheckInput
  { inputRules :: Rules
  , inputLimits :: ReadLimits
  , inputGitHub :: GitHub
  , inputHttp :: Http
  , inputContext :: Context
  -- ^ The issue, the criteria, the delivery report and the delivered commits.
  , inputWorkspace :: Workspace
  -- ^ The delivered code on disk.
  , inputGrantees :: [Text]
  , inputUnresolved :: [Text]
  -- ^ The delivered repositories whose delivered commit is not known: a
  -- cited tag or commit could not be looked up, or no branch head before
  -- the report could be read. None of their code was read.
  }

-- | The delivered repositories, each with its files, or 'Nothing' when
-- its code could not be read.
deliveredTrees :: CheckInput -> [(Target, Maybe [FilePath])]
deliveredTrees input =
  [ (target, workspaceFiles (inputWorkspace input) (targetRepo target))
  | target <- contextTargets (inputContext input)
  ]

-- | The delivered repositories whose code was not read: those whose tree
-- could not be read, then the unresolved ones.
unreadRepos :: [(Target, Maybe [FilePath])] -> [Text] -> [Text]
unreadRepos trees unresolved = [targetRepo target | (target, Nothing) <- trees] <> unresolved
