-- | What every job of a review is given: the settings, the clients and the
-- run folder.
module Dfreview.Job.Env
  ( Env (..)
  , newEnv
  , readInput
  , readOptionalInput
  , writeResult
  , pastDeadline
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Time (UTCTime, getCurrentTime)
import Dfreview.Artifact (Digests, Name, digestsFromEnv, readArtifact, readOptional, writeArtifact)
import Dfreview.Config (Root, findRoot)
import Dfreview.Config.Limits (Limits (..), ReadLimits (..), loadLimits)
import Dfreview.Config.Rules (Rules, loadRules)
import Dfreview.GitHub (GitHub, newGitHub)
import Dfreview.Http (Http, newHttp)

data Env = Env
  { envRoot :: Root
  , envLimits :: Limits
  , envRules :: Rules
  , envGitHub :: GitHub
  , envHttp :: Http
  , envDir :: FilePath
  -- ^ The run folder.
  , envDigests :: Digests
  -- ^ The digests this job was given for the artifacts it reads.
  }

-- | The environment of a job that works on a run folder.
newEnv :: FilePath -> Digests -> IO Env
newEnv dir given = do
  root <- findRoot
  limits <- loadLimits root
  rules <- loadRules root
  gitHub <- newGitHub
  http <- newHttp (readBodyBytes (limitsReads limits))
  fromEnvironment <- digestsFromEnv
  pure
    Env
      { envRoot = root
      , envLimits = limits
      , envRules = rules
      , envGitHub = gitHub
      , envHttp = http
      , envDir = dir
      , envDigests = given <> fromEnvironment
      }

-- | Read an earlier job's artifact from the run folder, by its digest.
readInput :: FromJSON a => Env -> Name -> IO a
readInput env = readArtifact (envDigests env) (envDir env)

-- | Read an earlier job's artifact when the run folder has it.
readOptionalInput :: FromJSON a => Env -> Name -> IO (Maybe a)
readOptionalInput env = readOptional (envDigests env) (envDir env)

-- | Write this job's artifact into the run folder. Returns its digest.
writeResult :: ToJSON a => Env -> Name -> a -> IO Text
writeResult env = writeArtifact (envDir env)

-- | Whether the review's deadline has passed: no model turn and no build
-- starts after it.
pastDeadline :: UTCTime -> IO Bool
pastDeadline deadline = (> deadline) <$> getCurrentTime
