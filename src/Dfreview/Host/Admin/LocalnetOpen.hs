-- | A LocalNet for a person to look at.
--
-- No port of a review's own LocalNet is open outside its session, and the
-- session is deleted at its end, so nobody can connect to it. This starts
-- the same one for a person instead: a session with one run that only
-- waits, with the networks, the probe, the test parties and the container
-- that a run of a review gets. The person enters that container.
module Dfreview.Host.Admin.LocalnetOpen (open) where

import Control.Monad (forM_)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (getCurrentTime)
import Dfreview.Config (Root (..))
import Dfreview.Config.Limits (Limits (..), TestLimits (..), loadLimits, minutesAfter)
import Dfreview.Sandbox.Docker (Phase (..), hostCommands, phaseName)
import Dfreview.Sandbox.Images (findImages, loadImages)
import Dfreview.Sandbox.Localnet.Tree (pinsDir, treeProblem)
import Dfreview.Sandbox.Names (localnetRoot, runContainer, sandboxRoot, sessionDirName, sessionTag, unixSeconds)
import Dfreview.Sandbox.Proxy (loadHostGroups)
import Dfreview.Sandbox.Session (SessionConfig (..), runSession)
import Dfreview.Text (plural)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Sandbox (PlannedRun (..), RunRecord (..))
import System.Directory (getTemporaryDirectory)
import System.FilePath ((</>))
import System.IO (hFlush, stdout)

-- | Start a LocalNet of a pinned version as a review does, say how to enter
-- it, and remove it when the minutes are over or the command is stopped.
open :: Root -> Int -> Text -> IO ()
open root@(Root repository) minutes version = do
  bundles <- localnetRoot
  -- the session asks this as well, but only once it has a disk, a network and a proxy, and after the words below are printed
  treeProblem (pinsDir repository) bundles version >>= mapM_ (fail . T.unpack)
  limits <- limitsTestEnvironment <$> loadLimits root
  groups <- loadHostGroups repository
  images <- loadImages root >>= either (pure . Left) findImages >>= either (fail . T.unpack) pure
  sessions <- sandboxRoot
  temporary <- getTemporaryDirectory
  now <- getCurrentTime
  let session = "open-" <> unixSeconds now
      tag = sessionTag session
      container = runContainer tag (plannedId waiting) (phaseName Test)
      config =
        SessionConfig
          { sessionId = session
          , sessionDir = sessions </> sessionDirName tag
          , sessionLogDir = temporary </> T.unpack session
          , sessionLimits = limits{testMinutesPerStep = minutes + 1, testMinutesPerReview = whole, testMinutesForVerdicts = 0}
          , sessionDeadline = minutesAfter whole now
          , sessionImages = images
          , sessionHostGroups = groups
          , sessionRepository = repository
          , sessionReruns = 0
          }
  TIO.putStrLn ("LocalNet " <> version <> " is ready in a few minutes. Enter it then with")
  TIO.putStrLn ("  docker exec -it " <> container <> " bash -c 'set -a; . \"$LOCALNET_ENV_FILE\"; exec bash'")
  TIO.putStrLn ("It goes after " <> plural minutes "minute" <> ", or when you press Ctrl-C. Its logs are in " <> T.pack (sessionLogDir config) <> ".")
  hFlush stdout
  records <- runSession hostCommands config [waiting]
  -- the run passes when its minutes are over, not when it never started or ended early
  forM_ [recordDetail record | record <- records, recordStatus record /= Pass] (fail . T.unpack)
  where
    -- the minutes asked for, after the 20 that a LocalNet may take to start;
    -- no verdicts follow, so the session may last until its deadline
    whole = minutes + 20
    waiting =
      PlannedRun
        { plannedId = "open"
        , plannedRepo = ""
        , plannedSha = ""
        , plannedCommand = ""
        , plannedFetch = "true"
        , plannedPackages = ""
        , plannedTest = "sleep " <> T.pack (show (60 * minutes))
        , plannedSources = []
        , plannedLocalnet = Just version
        , plannedRerun = Nothing
        , plannedMembers = []
        , plannedSkip = Nothing
        }
