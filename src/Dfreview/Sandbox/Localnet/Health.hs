-- | Whether a session's LocalNet still runs after a run on it: its canton,
-- splice, nginx and postgres containers run, and none of them had a
-- process killed at its memory limit. LocalNet's containers have no
-- restart policy, so one that stopped during a run is still down after it.
module Dfreview.Sandbox.Localnet.Health
  ( afterRun
  ) where

import Data.List (find)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Process (cmd)
import Dfreview.Sandbox.Docker (Commands (..), InternalNetwork (..))
import Dfreview.Sandbox.Localnet (LocalnetConfig (..))
import Dfreview.Sandbox.Localnet.Attach (runServices)
import Dfreview.Sandbox.Names (projectFilter)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Sandbox (Network (..), RunRecord (..))

-- | The record of a run, once LocalNet was read after it. A run on LocalNet
-- that did not pass while LocalNet was down, or when Docker did not answer,
-- is unverified, since what it shows may be an outage. Nothing tells
-- whether the run brought LocalNet down, so the record says only what
-- Docker said. A run that passed stays passed, and Docker is not asked.
afterRun :: Commands -> LocalnetConfig -> RunRecord -> IO RunRecord
afterRun commands localnet record
  | recordNetwork record == Localnet && recordStatus record /= Pass =
      maybe record unverified <$> localnetDown commands (internalName (localnetNetwork localnet))
  | otherwise = pure record
  where
    unverified down = record{recordStatus = Unverified, recordDetail = notCounted down <> recordDetail record}
    -- first, since the comment cuts a long reason at its end
    notCounted down = "LocalNet " <> localnetVersion localnet <> " " <> down <> ", so the run's result does not count: "

-- | What Docker says now of the LocalNet of this compose project, as
-- 'downOf' words it, or 'Nothing' when it still runs.
localnetDown :: Commands -> Text -> IO (Maybe Text)
localnetDown commands project = do
  ids <- commandsOutput commands (cmd "docker" (["ps", "-aq"] <> projectFilter project))
  states <- case T.words <$> ids of
    Just [] -> pure (Just "")
    Just found -> commandsOutput commands (cmd "docker" (["inspect", "--format", format] <> map T.unpack found))
    Nothing -> pure Nothing
  pure (downOf states)
  where
    format = "{{index .Config.Labels \"com.docker.compose.service\"}} {{.State.Status}} {{.State.OOMKilled}}"

-- | The services a run on LocalNet needs: those on the run network, and the
-- database behind them.
services :: [Text]
services = runServices <> ["postgres"]

-- | One service of LocalNet, as Docker says it is.
data ServiceState = ServiceState
  { serviceName :: Text
  , serviceStatus :: Text
  -- ^ Docker's word for its container's state, such as @running@.
  , serviceKilled :: Bool
  -- ^ Whether a process of it was killed at its memory limit.
  }

-- | The service on one line of what 'localnetDown' has Docker print.
serviceState :: Text -> Maybe ServiceState
serviceState line = case T.words line of
  [name, status, killed] -> Just ServiceState{serviceName = name, serviceStatus = status, serviceKilled = killed == "true"}
  _ -> Nothing

-- | What Docker said of LocalNet after a run, in words that follow its
-- name: what was down, or that Docker did not answer.
downOf :: Maybe Text -> Maybe Text
downOf Nothing = Just "could not be read after the run: Docker did not answer"
downOf (Just printed) = case mapMaybe down services of
  [] -> Nothing
  problems -> Just ("was down after the run: " <> T.intercalate ", " problems)
  where
    states = mapMaybe serviceState (T.lines printed)
    down name = case find ((== name) . serviceName) states of
      Nothing -> Just (name <> " is gone")
      Just service
        | serviceKilled service -> Just (name <> " had a process killed at its memory limit")
        | serviceStatus service == "running" -> Nothing
        | otherwise -> Just (name <> " " <> serviceStatus service)
