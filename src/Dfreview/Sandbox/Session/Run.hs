-- | One run of an open session: its phases, each in a container, the networks
-- each phase joins, and the record of how it ended.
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
  , restOf
  ) where

import Control.Exception (finally, onException)
import Control.Monad (guard)
import Data.ByteString qualified as BS
import Data.Containers.ListUtils (nubOrd)
import Data.List ((\\))
import Data.Maybe (fromMaybe, isNothing, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Dfreview.Config.Limits (TestLimits (..))
import Dfreview.Json (sha256Hex)
import Dfreview.Process (cmd)
import Dfreview.Regex (Regex, allCaptures, regex)
import Dfreview.Sandbox.Disk (removeFolder)
import Dfreview.Sandbox.Docker
import Dfreview.Sandbox.Images (Images (..))
import Dfreview.Sandbox.Localnet.Attach (Attached (..), localnetPrelude)
import Dfreview.Sandbox.Names
import Dfreview.Sandbox.Output
import Dfreview.Sandbox.Output.Counts (clean, testCounts)
import Dfreview.Sandbox.Proxy (HostGroups)
import Dfreview.Sandbox.Proxy.Logs (accessLogLines, accessLogSize, downloadedBytes, refusedHosts)
import Dfreview.Sandbox.Session.Usage (diskUsed, limitReached, sliceCpu)
import Dfreview.Steps (andThen, orWhy)
import Dfreview.Text (sentenceList)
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
  -- ^ How many reruns of the delivery's own runs the session may make.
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

-- | One run: its phases, each in a container, its result classified, and
-- its log kept under the run's id with its digest. A run that the plan
-- skips is not started, and one whose container docker did not start, whose
-- folder or log could not be written, or that the session's end or limits
-- left no room for, is not run. A run with no test command stops after
-- phase 1. The build of the packages between the phases is a head start:
-- phase 2 does what it leaves undone, and its result says what is wrong with
-- them. A run that asked for a LocalNet runs its phase 2 on the LocalNet
-- given, and any other run with no network. The record gives the network of
-- the phase that ran last.
--
-- All runs share the session's disk, so a run's folder is removed when the
-- run ends, also when it throws. Nothing needs it later: the logs are in
-- 'sessionLogDir', and a rerun has a folder of its own ('rerunOf', 'restOf').
oneRun :: Open -> Maybe Attached -> PlannedRun -> IO RunRecord
oneRun open localnet run
  | Just why <- plannedSkip run = pure (notRun run why)
  | otherwise = (`finally` removeFolder folder) $ do
      let network = networkPlanOf open localnet run
          reach = if T.null (networkTest network) then Offline else Localnet
      fetched <-
        orWhy "its folder could not be made" (createWritableFolder folder) `andThen` \() ->
          onePhase open network run Fetch
      case fetched of
        Left why -> pure (notRun run why)
        Right fetch -> do
          let next phase
                | phaseExit fetch == Just 0 && not (T.null (plannedFor run phase)) = Just <$> onePhase open network run phase
                | otherwise = pure Nothing
          packages <- next Packages
          tested <- next Test
          case sequence tested of
            Left why -> pure (notRun run ("its dependencies were fetched, but " <> why))
            Right test -> do
              let (status, detail) = classify reach fetch test
                  name = plannedId run <> ".log"
                  logPath = sessionLogDir config </> T.unpack name
                  phaseLogs = phaseLog fetch : map packagesLog (maybeToList packages) <> map phaseLog (maybeToList test)
                  logged = TE.encodeUtf8 (T.intercalate "\n" phaseLogs)
                  final = fromMaybe fetch test
              -- on a full disk of the host, the part that was written would leave the next run's log no space
              written <-
                orWhy "its commands ended, but its log could not be written" $
                  BS.writeFile logPath logged `onException` removePathForcibly logPath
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
                    , recordLog = Just LogFile{logName = name, logBytes = BS.length logged, logSha256 = sha256Hex logged}
                    }
  where
    config = openConfig open
    folder = folderOf open run

-- | What a run's log has of the step that builds the packages: what the step
-- printed, and then whether it reached its time limit, or why it did not start.
-- The run's result says neither, since phase 2 goes on all the same.
packagesLog :: Either Text PhaseOutcome -> Text
packagesLog = \case
  Left why -> "[dfreview] the packages were not built in a step of their own: " <> why
  Right built ->
    T.intercalate "\n" (phaseLog built : ["[dfreview] the build of the packages reached its time limit" | phaseTimedOut built])

-- | A run's folder on the session's disk, which its containers mount at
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

-- | The command that the plan has for a phase of a run, empty when it has none.
plannedFor :: PlannedRun -> Phase -> Text
plannedFor run = \case
  Fetch -> plannedFetch run
  Packages -> plannedPackages run
  Test -> plannedTest run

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
      _ -> " before its command could run"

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
          , containerCommand = phaseCommand (prelude <> plannedFor run phase) phase
          , containerNetwork = network
          }
      -- A run on LocalNet first starts its loopback forwarders and reads
      -- the parties and addresses of localnet.env into its environment.
      prelude = case (phase, networkLocalnetDir network) of
        (Test, Just _) -> localnetPrelude <> " && "
        _ -> ""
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
  pure (again, rerunWords run ("tests needed " <> need))

-- | What a rerun is, for its record and the log: of which run, and what became
-- of that one.
rerunWords :: PlannedRun -> Text -> Text
rerunWords run became = "a rerun of " <> plannedId run <> ", whose " <> became

-- | The tests of a Rust workspace once more without the packages that did not
-- build, given the log of a run that counted no test, since cargo then runs none
-- of the others, and what that is: a rerun of which run, and why. The names come
-- out of the log, which the delivery's code writes, so there is a rerun only
-- when each is one of the run's 'plannedMembers'. A package that was left out is
-- none of them any more, so when cargo stops at it again, since another needs
-- it, no rerun follows. At most 'restCap' such reruns follow a run.
restOf :: PlannedRun -> Text -> Maybe (PlannedRun, Text)
restOf run@PlannedRun{plannedId = ident, plannedMembers = members} logged = do
  guard (T.count "-rest" ident < restCap)
  guard (not (any null [stopped, others]) && all (`elem` members) stopped)
  pure
    ( run
        { plannedId = ident <> "-rest"
        , plannedRepo = plannedRepo run <> " (without " <> names <> ", which did not build)"
        , plannedCommand = leavingOut (plannedCommand run)
        , plannedTest = leavingOut (plannedTest run)
        , plannedMembers = others
        }
    , rerunWords run ("build stopped at " <> names)
    )
  where
    stopped = nubOrd (concat (allCaptures stoppedAt (clean logged)))
    names = sentenceList stopped
    others = members \\ stopped
    -- cargo takes --exclude only with --workspace, which the command that the comment shows leaves out
    leavingOut = T.replace "cargo test" (T.unwords ("cargo test --workspace" : map ("--exclude " <>) stopped)) . T.replace " --workspace" ""

-- | The most reruns without the packages that did not build that follow a run.
restCap :: Int
restCap = 2

-- | The package at which cargo stops, when its code does not compile or its
-- build script fails.
stoppedAt :: Regex
stoppedAt = regex "^error: (?:could not compile|failed to run custom build command for) `([^\\s`]+)"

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
