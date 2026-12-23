-- | The reaper removes what a crashed session left on the test host.
--
-- A session removes its own containers, networks and disk when it ends.
-- If the service is killed first, they stay. Each of them carries the
-- session's deadline as a label, so the reaper, which a systemd timer runs
-- every five minutes, can tell that a session is over: it removes the
-- containers, volumes and networks whose deadline passed more than a margin
-- ago, and then the session's folder with its disk.
--
-- It touches only what carries the session label and has a name of ours,
-- and only folders with the name of a session folder.
module Dfreview.Host.Admin.Reap
  ( Kind (..)
  , Resource (..)
  , parseResources
  , owned
  , expired
  , readListing
  , listResources
  , removeResource
  , resourceText
  , sessionDirs
  , reap
  ) where

import Control.Monad (filterM, forM_, unless, when)
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time.Clock.POSIX (getPOSIXTime, utcTimeToPOSIXSeconds)
import Dfreview.Process (Cmd, Finished (..), cmd, run)
import Dfreview.Sandbox.Disk (removeSessionDir)
import Dfreview.Sandbox.Names (deadlineLabel, isSessionDirName, ownedPrefix, sandboxRoot, sessionLabel)
import System.Directory (doesDirectoryExist, getModificationTime, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath (takeFileName, (</>))
import Text.Read (readMaybe)

-- | The kinds of Docker resource a session makes, in the order they must
-- be removed: a volume or a network cannot go while a container uses it.
data Kind = Container | Volume | Network
  deriving stock (Eq, Show, Enum, Bounded)

-- | A kind in words, for the messages of the reaper and the cleanup:
-- container, volume or network.
kindText :: Kind -> Text
kindText kind = T.toLower (T.pack (show kind))

-- | One labelled resource.
data Resource = Resource
  { resourceKind :: Kind
  , resourceId :: Text
  , resourceName :: Text
  , resourceSession :: Text
  -- ^ The tag of the session it belongs to.
  , resourceDeadline :: Maybe Integer
  -- ^ The session's deadline in seconds since 1970, when the label holds
  -- a number.
  }
  deriving stock (Eq, Show)

-- | The command that lists the labelled resources of a kind, one a line:
-- id, name, session and deadline.
listCommand :: Kind -> Cmd
listCommand kind = cmd "docker" (verb <> ["--filter", "label=" <> T.unpack sessionLabel, "--format", T.unpack format])
  where
    verb = case kind of
      Container -> ["ps", "-a"]
      Volume -> ["volume", "ls"]
      Network -> ["network", "ls"]
    format = T.unwords [identity, name, label sessionLabel, label deadlineLabel]
    (identity, name) = case kind of
      Container -> ("{{.ID}}", "{{.Names}}")
      Volume -> ("{{.Name}}", "{{.Name}}")
      Network -> ("{{.ID}}", "{{.Name}}")
    label key = "{{.Label \"" <> key <> "\"}}"

-- | Read the lines 'listCommand' prints. A line with fewer than three
-- words is not a resource of a session and is skipped.
parseResources :: Kind -> Text -> [Resource]
parseResources kind listing =
  [ Resource{resourceKind = kind, resourceId = identity, resourceName = name, resourceSession = session, resourceDeadline = deadlineOf rest}
  | identity : name : session : rest <- map T.words (T.lines listing)
  ]
  where
    deadlineOf = \case
      [text] -> readMaybe (T.unpack text)
      _ -> Nothing

-- | Whether the resource has one of our names. Something else that
-- happens to carry the label is left alone.
owned :: Resource -> Bool
owned = T.isPrefixOf ownedPrefix . resourceName

-- | Whether the resource's deadline passed more than the margin ago. A
-- resource without a readable deadline never expires here; the full
-- cleanup removes it.
expired :: Integer -> Integer -> Resource -> Bool
expired now margin resource = case resourceDeadline resource of
  Just deadline -> now - deadline > margin
  Nothing -> False

-- | The resources a listing of one kind found, or why Docker could not
-- list them. A failed listing is not read as no resources: the reaper
-- would then take the folder of a session that is still running for one
-- that no container uses.
readListing :: Kind -> Finished -> Either Text [Resource]
readListing kind finished
  | finishedExit finished == 0 = Right (parseResources kind (finishedOut finished))
  | otherwise = Left ("docker could not list the " <> kindText kind <> "s: " <> T.strip (finishedErr finished))

-- | The Docker resources of one kind that carry the bot's labels. A
-- listing that fails stops the program before it removes anything.
listResources :: Kind -> IO [Resource]
listResources kind = do
  finished <- run (listCommand kind)
  either (fail . T.unpack) pure (readListing kind finished)

-- | A resource in words, for the messages of the reaper and the cleanup.
resourceText :: Resource -> Text
resourceText resource =
  kindText (resourceKind resource) <> " " <> resourceName resource <> " of session " <> resourceSession resource

-- | Remove one resource. A failure is printed and does not stop the rest.
removeResource :: Resource -> IO ()
removeResource resource = do
  finished <- run $ case resourceKind resource of
    Container -> cmd "docker" ["rm", "--force", "--volumes", T.unpack (resourceId resource)]
    Volume -> cmd "docker" ["volume", "rm", T.unpack (resourceName resource)]
    Network -> cmd "docker" ["network", "rm", T.unpack (resourceId resource)]
  unless (finishedExit finished == 0) $
    TIO.putStrLn ("could not remove the " <> resourceText resource <> ": " <> T.strip (finishedErr finished))

-- | The session folders under the host's folder of sessions.
sessionDirs :: FilePath -> IO [FilePath]
sessionDirs root = do
  present <- doesDirectoryExist root
  names <- if present then listDirectory root else pure []
  filterM doesDirectoryExist [root </> name | name <- names, isSessionDirName name]

-- | How long after its deadline a session's resources are left alone, in
-- seconds: @DFREVIEW_REAP_MARGIN@, or 15 minutes.
reapMargin :: IO Integer
reapMargin = do
  named <- lookupEnv "DFREVIEW_REAP_MARGIN"
  case named of
    Nothing -> pure 900
    Just text -> maybe (fail "DFREVIEW_REAP_MARGIN must be a number of seconds") pure (readMaybe text)

-- | Remove what expired sessions left. With the flag set, only print what
-- would be removed.
reap :: Bool -> IO ()
reap dryRun = do
  now <- round <$> getPOSIXTime
  margin <- reapMargin
  resources <- concatMap (filter owned) <$> mapM listResources [minBound .. maxBound]
  let dead = filter (expired now margin) resources
      deadSessions = nub (map resourceSession dead)
      stillRunning tag = any (\r -> resourceKind r == Container && resourceSession r == tag && r `notElem` dead) resources
  forM_ dead $ \resource -> act (resourceText resource) (removeResource resource)
  root <- sandboxRoot
  dirs <- sessionDirs root
  forM_ dirs $ \dir -> do
    let tag = T.drop (T.length ownedPrefix + 4) (T.pack (takeFileName dir))
    modified <- round . utcTimeToPOSIXSeconds <$> getModificationTime dir
    let old = now - modified > margin
    when (not (stillRunning tag) && (old || tag `elem` deadSessions)) $
      act ("the folder " <> T.pack dir) (removeSessionDir dir)
  where
    act what action
      | dryRun = TIO.putStrLn ("would remove " <> what)
      | otherwise = TIO.putStrLn ("removing " <> what) >> action
