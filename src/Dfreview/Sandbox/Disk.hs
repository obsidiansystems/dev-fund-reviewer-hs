-- | The disk of one session. Docker cannot cap the size of a folder it
-- mounts into a container, so a session's work folder is an ext4 file
-- system inside a file of a fixed size, mounted at @\<session folder\>\/w@.
-- A run that fills it gets "no space left on device" and cannot fill the
-- host's disk.
--
-- Mounting needs root. The test host service runs as root, so its sessions
-- are always capped. A developer who runs a session as another user gets a
-- plain folder with no cap, and a warning, and a failed run is then
-- unverified when the disk of that developer's machine is full.
module Dfreview.Sandbox.Disk
  ( Workspace (..)
  , withWorkspace
  , imageFile
  , mountPoint
  , createCommands
  , createDisk
  , destroyDisk
  , removeSessionDir
  , removeFolder
  ) where

import Control.Exception (IOException, bracket, finally, try)
import Control.Monad (unless, void, when)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Process (Cmd, Finished (..), cmd, render, run, succeeds)
import Dfreview.Steps (orWhy)
import System.Directory
  ( createDirectoryIfMissing
  , doesPathExist
  , pathIsSymbolicLink
  , removeDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Posix.User (getEffectiveUserID)

-- | Where a session's runs keep their files.
data Workspace = Workspace
  { workspaceDir :: FilePath
  , workspaceCapped :: Bool
  -- ^ Whether the folder is a file system of a fixed size.
  }
  deriving stock (Eq, Show)

-- | The file that holds the session's file system.
imageFile :: FilePath -> FilePath
imageFile sessionDir = sessionDir </> "ws.img"

-- | Where that file system is mounted.
mountPoint :: FilePath -> FilePath
mountPoint sessionDir = sessionDir </> "w"

-- | The commands that make a file system of the given size in GiB and
-- mount it. The mount allows no set-uid programs and no device files.
createCommands :: FilePath -> Int -> [Cmd]
createCommands sessionDir gib =
  [ cmd "fallocate" ["-l", show gib <> "G", imageFile sessionDir]
  , cmd "mkfs.ext4" ["-q", "-m", "0", "-E", "nodiscard", imageFile sessionDir]
  , cmd "mount" ["-o", "loop,nosuid,nodev", imageFile sessionDir, mountPoint sessionDir]
  ]

-- | Run a session's work in its workspace, and remove the workspace
-- afterwards whether or not the work failed. 'Left' says why the disk
-- could not be made; the work is then not started.
withWorkspace :: FilePath -> Int -> (Workspace -> IO a) -> IO (Either Text a)
withWorkspace sessionDir gib work = do
  createDirectoryIfMissing True sessionDir
  root <- (== 0) <$> getEffectiveUserID
  if root
    then bracket (createDisk sessionDir gib) (\_ -> removeSessionDir sessionDir) $ \case
      Left problem -> pure (Left problem)
      Right () -> Right <$> work (Workspace (mountPoint sessionDir) True)
    else do
      hPutStrLn stderr "dfreview: not running as root, so this session's disk has no size limit"
      createDirectoryIfMissing True (mountPoint sessionDir)
      (Right <$> work (Workspace (mountPoint sessionDir) False)) `finally` removeSessionDir sessionDir

-- | Make and mount the session's file system, open to every user so that
-- the unprivileged user of a run's container can write to it. When a step
-- fails, whatever the earlier steps made is removed again.
createDisk :: FilePath -> Int -> IO (Either Text ())
createDisk sessionDir gib = do
  refusal <- refusalOf sessionDir gib
  case refusal of
    Just problem -> pure (Left problem)
    Nothing -> do
      createDirectoryIfMissing True (mountPoint sessionDir)
      failure <- firstFailure (createCommands sessionDir gib)
      case failure of
        Just problem -> destroyDisk sessionDir >> pure (Left problem)
        Nothing -> do
          quietly (removeDirectory (mountPoint sessionDir </> "lost+found"))
          setFileMode (mountPoint sessionDir) 0o777
          pure (Right ())

-- | Why a disk is not made in this folder: the size is out of range, a disk
-- is already there, or one of the paths is a symbolic link that would send
-- the image or the mount somewhere else.
refusalOf :: FilePath -> Int -> IO (Maybe Text)
refusalOf sessionDir gib
  | gib < 1 || gib > 9999 = pure (Just "the size of a session's disk must be 1 to 9999 GiB")
  | otherwise = do
      imageThere <- doesPathExist (imageFile sessionDir)
      links <- mapM isLink [sessionDir, imageFile sessionDir, mountPoint sessionDir]
      pure $
        if imageThere
          then Just (T.pack (imageFile sessionDir) <> " exists already")
          else
            if or links
              then Just (T.pack sessionDir <> " is not a plain session folder: it holds a symbolic link")
              else Nothing
  where
    isLink path = either (\(_ :: IOException) -> False) id <$> try (pathIsSymbolicLink path)

-- | Run the commands in order and stop at the first that fails, with what
-- it said.
firstFailure :: [Cmd] -> IO (Maybe Text)
firstFailure = \case
  [] -> pure Nothing
  command : rest -> do
    finished <- run command
    if finishedExit finished == 0
      then firstFailure rest
      else pure (Just (render command <> ": " <> T.strip (finishedErr finished)))

-- | Unmount the session's file system and delete its file. Safe to call
-- when there is nothing to remove. An unmount that fails because a process
-- still has a file open is retried as a lazy unmount.
destroyDisk :: FilePath -> IO ()
destroyDisk sessionDir = do
  mounted <- succeeds (cmd "findmnt" ["-rn", mountPoint sessionDir])
  when mounted $ do
    unmounted <- succeeds (cmd "umount" [mountPoint sessionDir])
    unless unmounted (void (run (cmd "umount" ["-l", mountPoint sessionDir])))
  quietly (removeFile (imageFile sessionDir))
  removeFolder (mountPoint sessionDir)

-- | Remove a session's disk and then its whole folder. Files that this
-- user may not delete are left behind.
removeSessionDir :: FilePath -> IO ()
removeSessionDir sessionDir = do
  destroyDisk sessionDir
  removeFolder sessionDir

-- | Remove a folder and everything in it, without following a link. What
-- this user may not delete is left behind, and standard error names the
-- folder and says why.
removeFolder :: FilePath -> IO ()
removeFolder folder = orWhy (T.pack folder <> " could not be removed whole") (removePathForcibly folder) >>= either say pure
  where
    say why = hPutStrLn stderr (T.unpack ("dfreview: " <> why))

-- | Run an action and ignore a failure to touch the file system.
quietly :: IO () -> IO ()
quietly action = do
  result <- try action
  case result of
    Left (_ :: IOException) -> pure ()
    Right () -> pure ()
