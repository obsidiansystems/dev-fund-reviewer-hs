-- | One run of an open session: its two phases in two containers, the
-- networks each phase joins, and the record of how it ended.
-- "Dfreview.Sandbox.Session" opens and closes what the runs share.
module Dfreview.Sandbox.Session.Run
  ( SessionConfig (..)
  , Open (..)
  , tagOf
  , labelsOf
  , oneRun
  , phaseSeconds
  , notRun
  , rerunOf
  ) where

import Control.Exception (finally, onException)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime)
import Dfreview.Config.Limits (TestLimits (..))
import Dfreview.Json (sha256Hex)
import Dfreview.Process (cmd)
import Dfreview.Sandbox.Disk (removeFolder)
import Dfreview.Sandbox.Docker
import Dfreview.Sandbox.Images (Images (..))
import Dfreview.Sandbox.Localnet.Attach (Attached (..), localnetPrelude)
import Dfreview.Sandbox.Names
import Dfreview.Sandbox.Output
import Dfreview.Sandbox.Output.Counts (testCounts)
import Dfreview.Sandbox.Proxy (HostGroups)
import Dfreview.Sandbox.Proxy.Logs (accessLogLines, accessLogSize, downloadedBytes, refusedHosts)
import Dfreview.Sandbox.Session.Usage (diskUsed, limitReached, sliceCpu)
import Dfreview.Steps (andThen, orWhy)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Sandbox (LogFile (..), Network (..), PlannedRun (..), Rerun (..), RunRecord (..))
import System.Directory (removePathForcibly)
import System.FilePath ((</>))

-- | What a session is given: its identity, its folder, its limits, the
-- images it runs, and the hosts its proxy may reach.
data SessionConfig = SessionConfig
  { sessionId :: Text
  -- ^ A name for the session, made from the review it serves, or from the
  -- time a person opened it.
  , sessionDir :: FilePath
  -- ^ The session's own folder, under the host's folder of sessions.
  , sessionLimits :: TestLimits
  , sessionDeadline :: UTCTime
  -- ^ The review's deadline. The session ends before it
  -- ('Dfreview.Sandbox.Session.sessionEnd').
  , sessionImages :: Images
  , sessionLogDir :: FilePath
  -- ^ Where each run's log is kept. For a review it is the @logs@ folder of
  -- the run folder, where the jobs that read a log look for it.
  , sessionHostGroups :: HostGroups
  , sessionRepository :: FilePath
  -- ^ The bot's repository, whose @sandbox\/localnet\/@ holds the pins.
  , sessionReruns :: Int
  -- ^ How many runs of the delivery may run once more on LocalNet.
  }
  deriving stock (Eq, Show)

-- | A session that is open: what every run of it needs to know.
data Open = Open
  { openConfig :: SessionConfig
  , openCommands :: Commands
  , openRuntime :: Text
  , openWork :: FilePath
  -- ^ The session's disk, where each run has a folder.
  , openNumber :: Int
  -- ^ Which of the session subnets this session got.
  , openProxyUrl :: Text
  , openProxyLog :: FilePath
  -- ^ The folder where the proxy writes its logs.
  , openEnd :: UTCTime
  -- ^ When the session ends ('Dfreview.Sandbox.Session.sessionEnd').
  , openCpuBefore :: Maybe Integer
  -- ^ What 'sliceCpu' gave once the session's proxy ran: the CPU time of
  -- earlier sessions, which this one is not held to.
  }

-- | The session's short name, which is part of every name it gives.
tagOf :: SessionConfig -> Text
tagOf = sessionTag . sessionId

-- | The labels of everything the session makes.
labelsOf :: SessionConfig -> Labels
labelsOf config = Labels{labelsSession = tagOf config, labelsDeadline = sessionDeadline config}

-- | One run: its two phases in two containers, its result classified, and
-- its log kept under the run's id with its digest. A run that the plan
-- skips is not started, and one whose container docker did not start, whose
-- folder or log could not be written, or that the session's end or limits
-- left no room for, is not run. A run with no test command stops after
-- phase 1. A run that asked for a LocalNet runs its phase 2 on the LocalNet
-- given, and any other run with no network. The record gives the network of
-- the phase that ran last.
--
-- All runs share the session's disk, so a run's folder is removed when the
-- run ends, also when it throws. Nothing needs it later: the logs are in
-- 'sessionLogDir', and a rerun has a folder of its own ('rerunOf').
oneRun :: Open -> Maybe Attached -> PlannedRun -> IO RunRecord
oneRun open localnet run
  | Just why <- plannedSkip run = pure (notRun run why)
  | otherwise = (`finally` removeFolder folder) $ do
      let network = networkPlanOf open localnet run
          hasTest = not (T.null (plannedTest run))
          reach = if T.null (networkTest network) then Offline else Localnet
      fetched <-
        orWhy "its folder could not be made" (createWritableFolder folder) `andThen` \() ->
          onePhase open network run Fetch
      case fetched of
        Left why -> pure (notRun run why)
        Right fetch -> do
          tested <- if phaseExit fetch == Just 0 && hasTest then Just <$> onePhase open network run Test else pure Nothing
          case sequence tested of
            Left why -> pure (notRun run ("its dependencies were fetched, but " <> why))
            Right test -> do
              let (status, detail) = classify reach fetch test
                  name = plannedId run <> ".log"
                  logPath = sessionLogDir config </> T.unpack name
                  bytes = combinedLog fetch test
                  final = fromMaybe fetch test
              -- on a full disk of the host, the part that was written would leave the next run's log no space
              written <-
                orWhy "its commands ended, but its log could not be written" $
                  TIO.writeFile logPath bytes `onException` removePathForcibly logPath
              pure $ case written of
                Left why -> notRun run why
                Right () ->
                  RunRecord
                    { recordId = plannedId run
                    , recordRepo = plannedRepo run
                    , recordSha = plannedSha run
                    , recordCommand = plannedCommand run
                    , recordStatus = status
                    , recordDetail = detail
                    , recordExit = phaseExit final
                    , recordTimedOut = phaseTimedOut final
                    , recordNetwork = maybe PackageSources (const reach) test
                    , recordTests = recordedCounts detail final
                    , recordLog = Just LogFile{logName = name, logBytes = T.length bytes, logSha256 = sha256Hex (TE.encodeUtf8 bytes)}
                    }
  where
    config = openConfig open
    folder = folderOf open run

-- | A run's folder on the session's disk, which its two containers mount at
-- @\/w@.
folderOf :: Open -> PlannedRun -> FilePath
folderOf open run = openWork open </> T.unpack (plannedId run)

-- | The networks one run gets: the session's for its fetch, and the
-- LocalNet run network for its test when the run asked for a LocalNet.
networkPlanOf :: Open -> Maybe Attached -> PlannedRun -> NetworkPlan
networkPlanOf open localnet run =
  NetworkPlan
    { networkFetch = sessionNetwork (tagOf (openConfig open))
    , networkTest = maybe "" attachedNetwork used
    , networkProxyUrl = openProxyUrl open
    , networkHosts = maybe [] attachedHosts used
    , networkLocalnetDir = attachedDir <$> used
    }
  where
    used = if isNothing (plannedLocalnet run) then Nothing else localnet

-- | One phase of one run, in the time that 'phaseSeconds' gives it. 'Left'
-- says why it did not start.
onePhase :: Open -> NetworkPlan -> PlannedRun -> Phase -> IO (Either Text PhaseOutcome)
onePhase open network run phase =
  phaseSeconds open phase `andThen` startPhase open network run phase

-- | The seconds that a phase may take when it starts now: the time limit of
-- a step, cut to the time the session has left. 'Left' says why it may not
-- start: the session's time is over, or the session has reached a limit.
phaseSeconds :: Open -> Phase -> IO (Either Text Int)
phaseSeconds open phase = do
  cpu <- sliceCpu (openCommands open)
  downloaded <- downloadedBytes (openProxyLog open) (openEnd open)
  let reached = limitReached limits ((-) <$> cpu <*> openCpuBefore open) downloaded
  -- the clock is read last, since reading a long access log takes from the time left
  inTime (openEnd open) (testMinutesPerStep limits * 60) (late <> beforeStart) $ \seconds ->
    pure (maybe (Right seconds) (\limit -> Left (limit <> beforeStart)) reached)
  where
    limits = sessionLimits (openConfig open)
    late = (if phase == Fetch then "time limit: " else "") <> windowEnded
    beforeStart = case phase of
      Fetch -> " before the run could start"
      Test -> " before its command could run"

-- | One phase of one run, in its own container, which is killed when it
-- outlives a time limit in seconds ('runOrKill'). The container is removed
-- afterwards whatever became of it. 'Left' says why docker did not start
-- the container.
startPhase :: Open -> NetworkPlan -> PlannedRun -> Phase -> Int -> IO (Either Text PhaseOutcome)
startPhase open network run phase seconds = do
  let config = openConfig open
      commands = openCommands open
      dir = folderOf open run
      logFile = sessionLogDir config </> T.unpack (plannedId run <> "-" <> phaseName phase <> ".log")
      container =
        Container
          { containerName = runContainer (tagOf config) (plannedId run) (phaseName phase)
          , containerImage = imagesRun (sessionImages config)
          , containerRuntime = openRuntime open
          , containerLabels = labelsOf config
          , containerDir = dir
          , containerPhase = phase
          , containerCommand = phaseCommand (if phase == Fetch then plannedFetch run else testOf) phase
          , containerNetwork = network
          }
      -- A run on LocalNet first starts its loopback forwarders and reads
      -- the parties and addresses of localnet.env into its environment.
      testOf = case networkLocalnetDir network of
        Just _ -> localnetPrelude <> " && " <> plannedTest run
        Nothing -> plannedTest run
      state =
        commandsOutput commands $
          cmd "docker" ["container", "inspect", "--format", "{{.State.StartedAt}} {{.State.OOMKilled}}", T.unpack (containerName container)]
      remove = runDocker commands (containerRemoveArgs (containerName container)) 60 "/dev/null"
  -- Runs go one at a time, so the lines the proxy logs during a phase are
  -- that phase's own: those after what its access log held before.
  before <- accessLogSize (openProxyLog open)
  (`finally` remove) $ do
    (code, timedOut) <- runOrKill commands (testContainer (sessionLimits config)) container seconds logFile
    logged <- readLog logFile
    -- asked before the container is removed, and not after a phase that ended
    -- well or reached its time limit, where the answers are not used: whether
    -- it started at all, whether a process of it was killed for its memory,
    -- and how full the disk is. An exit of 0 alone rules out neither of the
    -- last two: a Node project's tests run after its build, also after one
    -- that was killed.
    (inspected, used) <-
      if timedOut || cleanExit code (failedBuild logged) (testCounts logged)
        then pure (Nothing, Nothing)
        else (,) <$> state <*> diskUsed commands dir
    refused <- refusedHosts <$> accessLogLines (openProxyLog open) before
    let (startedAt, oomKilled) = case T.words <$> inspected of
          Just (started : rest) -> (Just started, rest == ["true"])
          _ -> (Nothing, False)
    pure $ case notStarted code startedAt logged of
      Just why -> Left why
      Nothing ->
        Right
          PhaseOutcome
            { phaseExit = code
            , phaseTimedOut = timedOut
            , phaseOomKilled = oomKilled
            , phaseDiskUsed = used
            , phaseLog = logged
            , phaseRefused = refused
            }

combinedLog :: PhaseOutcome -> Maybe PhaseOutcome -> Text
combinedLog fetch test = phaseLog fetch <> "\n" <> maybe "" phaseLog test

-- | A run of the delivery once more, on the LocalNet the plan gave it, when
-- its failed tests needed what a LocalNet can give, and what it is: a rerun
-- of which run, and why. It is not started when the plan has no version for
-- it, and its record says why.
rerunOf :: PlannedRun -> RunRecord -> Maybe (PlannedRun, Text)
rerunOf run record = do
  planned <- plannedRerun run
  need <- localnetNeedOf (recordDetail record)
  let rerun = run{plannedId = plannedId run <> "-localnet", plannedRerun = Nothing}
      again = case planned of
        RerunOn version -> rerun{plannedLocalnet = Just version}
        NoRerun why -> rerun{plannedSkip = Just why}
  pure (again, "a rerun of " <> plannedId run <> ", whose tests needed " <> need)

-- | The record of a run that never started, or whose log could not be
-- written, with the reason and no log.
notRun :: PlannedRun -> Text -> RunRecord
notRun run why =
  RunRecord
    { recordId = plannedId run
    , recordRepo = plannedRepo run
    , recordSha = plannedSha run
    , recordCommand = plannedCommand run
    , recordStatus = Unverified
    , recordDetail = "not run: " <> why
    , recordExit = Nothing
    , recordTimedOut = False
    , recordNetwork = Offline
    , recordTests = Nothing
    , recordLog = Nothing
    }
