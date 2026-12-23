-- | The plans the host has taken, kept in one file of the host's data
-- folder, so that a restart keeps the waiting plans and the day's count for
-- each issue, and the lines the host writes about them to its journal.
module Dfreview.Host.Queue.Store
  ( -- * Reading and writing the queue
    loadPlans
  , savePlans
  , modifyAndSave
  , untilSaved

    -- * The journal
  , say
  , orSay
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar)
import Control.Exception (IOException, try)
import Control.Monad (void, when)
import Data.Aeson (eitherDecodeStrict', encode)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Host.Queue (PlanRecord (planRecordId), journalLines)
import Dfreview.Text (plural)
import GHC.IO.Exception (ioe_description)
import System.Directory (doesFileExist, renameFile)
import System.IO (stderr)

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
-- hold is released, so that the file never lags behind memory. The journal
-- then gets a line for each plan that is new or changed.
modifyAndSave :: FilePath -> MVar (Map Text PlanRecord) -> (Map Text PlanRecord -> IO (Map Text PlanRecord, a)) -> IO a
modifyAndSave path state change = modifyMVar state $ \plans -> do
  (plans', result) <- change plans
  when (plans' /= plans) $ do
    savePlans path plans'
    mapM_ say (journalLines plans plans')
  pure (plans', result)

-- | Run an action that saves the queue, and run it again after so many
-- seconds while it throws an 'IOException'. Every kind is tried again, since
-- a full disk, a wrong mode and a lost mount end when the host is repaired.
untilSaved :: Int -> IO a -> IO a
untilSaved seconds save = try save >>= either again pure
  where
    again problem = do
      say ("the queue is not saved, and is tried again in " <> plural seconds "second" <> ": " <> T.pack (show (problem :: IOException)))
      threadDelay (seconds * 1_000_000)
      untilSaved seconds save

-- | Write a line to the service's journal, in one piece, so that the lines
-- of two threads do not mix. One that cannot be written ends no thread.
say :: Text -> IO ()
say line = void (try (BS.hPutStr stderr (TE.encodeUtf8 ("dfreview-host: " <> line <> "\n"))) :: IO (Either IOException ()))

-- | Run an action, and say what was not done if it throws an 'IOException'.
-- The line leaves out the failure's path, which can hold a plan's id.
orSay :: Text -> IO () -> IO ()
orSay what action = try action >>= either (\problem -> say (what <> ": " <> T.pack (ioe_description problem))) pure
