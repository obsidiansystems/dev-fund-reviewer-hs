-- | The plans the host has taken, kept in one file of the host's data
-- folder, so that a restart keeps the waiting plans and the day's count for
-- each issue.
module Dfreview.Host.Queue.Store
  ( -- * Reading and writing the queue
    loadPlans
  , savePlans
  , modifyAndSave
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar)
import Control.Exception (IOException, try)
import Control.Monad (when)
import Data.Aeson (eitherDecodeStrict', encode)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Host.Queue (PlanRecord (planRecordId))
import System.Directory (doesFileExist, renameFile)

-- | The plans in the file at a path, or why the file could not be read or
-- parsed. A file that does not exist is no plans, which is the state of a
-- host that has never taken one.
loadPlans :: FilePath -> IO (Either Text (Map Text PlanRecord))
loadPlans path = do
  there <- doesFileExist path
  if not there
    then pure (Right Map.empty)
    else do
      contents <- try (BS.readFile path) :: IO (Either IOException ByteString)
      pure $ case contents of
        Left problem -> Left (withReason path (show problem))
        Right bytes -> case eitherDecodeStrict' bytes of
          Left problem -> Left (withReason path problem)
          Right records ->
            Right (Map.fromList [(planRecordId record, record) | record <- records])

-- | A sentence that names the file and the first line of why it could not
-- be read.
withReason :: FilePath -> String -> Text
withReason path problem =
  "the host's queue of plans, " <> T.pack path <> ", could not be read: " <> T.takeWhile (/= '\n') (T.pack problem)

-- | Write the plans as a JSON array, under the file's own name, by writing
-- the whole array to a temporary file beside it and renaming that over it.
-- The file on disk is therefore always a whole one, even if the host stops
-- while it saves.
savePlans :: FilePath -> Map Text PlanRecord -> IO ()
savePlans path plans = do
  let temporary = path <> ".new"
  BL.writeFile temporary (encode (Map.elems plans))
  renameFile temporary path

-- | Change the queue while holding it, and save a changed map before the
-- hold is released, so that the file never lags behind memory.
modifyAndSave :: FilePath -> MVar (Map Text PlanRecord) -> (Map Text PlanRecord -> IO (Map Text PlanRecord, a)) -> IO a
modifyAndSave path state change = modifyMVar state $ \plans -> do
  (plans', result) <- change plans
  when (plans' /= plans) $ savePlans path plans'
  pure (plans', result)
