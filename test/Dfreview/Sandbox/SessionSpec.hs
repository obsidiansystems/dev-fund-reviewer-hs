-- | What a session does on a stand-in for Docker: which runs it starts,
-- why a run does not start, and that it removes every container and
-- network it made, also when a step fails or throws. The stand-in answers
-- in Docker's own form, unless a rule of the example says otherwise.
module Dfreview.Sandbox.SessionSpec (spec) where

import Data.ByteString qualified as BS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf, isSuffixOf, nub, (\\))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (addUTCTime, getCurrentTime)
import Dfreview.Config.Limits (ContainerLimits (..), TestLimits (..))
import Dfreview.Process (Cmd (..))
import Dfreview.Sandbox.Docker (Commands (..))
import Dfreview.Sandbox.Images (Images (..))
import Dfreview.Sandbox.Names (sessionNetwork, sessionTag)
import Dfreview.Sandbox.Proxy (HostGroups (..))
import Dfreview.Sandbox.Session (SessionConfig (..), runSession)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Sandbox (PlannedRun (..), RunRecord (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = around (withSystemTempDirectory "dfreview-session") $ describe "Dfreview.Sandbox.Session" $ do
  it "runs both phases of each run and removes every container and network it made" $ \dir -> do
    (records, calls) <- session dir [] [planned "a1" Nothing, planned "a2" Nothing]
    map recordStatus records `shouldBe` [Pass, Pass]
    started calls `shouldBe` ["a1-fetch", "a1-test", "a2-fetch", "a2-test"]
    leftOver calls `shouldBe` []

  it "runs nothing when Docker refuses the five subnets it is asked for, and says so for each run" $ \dir -> do
    let overlap = "Error response from daemon: invalid pool request: Pool overlaps with other one on this address space"
        why = "not run: the session's network could not be created"
    (records, calls) <- session dir [on ["docker", "network", "create"] (answer 1 overlap)] [planned "a1" Nothing, planned "a2" Nothing]
    unstarted records `shouldBe` [("a1", why), ("a2", why)]
    length (filter (["docker", "network", "create"] `isPrefixOf`) calls) `shouldBe` 5
    started calls `shouldBe` []
    leftOver calls `shouldBe` []

  it "starts no phase 2 after a fetch that failed, and goes on with the next run" $ \dir -> do
    (records, calls) <- session dir [container "-a1-fetch" (answer 101 cargoFetchFailed)] [planned "a1" Nothing, planned "a2" Nothing]
    map recordStatus records `shouldBe` [Unverified, Pass]
    map recordExit records `shouldBe` [Just 101, Just 0]
    started calls `shouldBe` ["a1-fetch", "a2-fetch", "a2-test"]
    leftOver calls `shouldBe` []

  it "removes the run's container, the proxy and the network when a run throws" $ \dir -> do
    (commands, calls) <- standIn (container "-a1-test" (ioError (userError "the host's disk is full")) : healthy)
    config <- sessionIn dir
    runSession commands config [planned "a1" Nothing, planned "a2" Nothing] `shouldThrow` anyIOException
    ran <- calls
    started ran `shouldBe` ["a1-fetch", "a1-test"]
    leftOver ran `shouldBe` []

-- | Run a session of these runs on the stand-in, with the example's rules
-- before those of a healthy host: the runs' records, and every command
-- the session ran.
session :: FilePath -> [Rule] -> [PlannedRun] -> IO ([RunRecord], [[String]])
session dir rules runs = do
  (commands, calls) <- standIn (rules <> healthy)
  config <- sessionIn dir
  records <- runSession commands config runs
  ran <- calls
  pure (records, ran)

-- | A session of review 554, in a folder of its own, with an hour left
-- before the review's deadline.
sessionIn :: FilePath -> IO SessionConfig
sessionIn dir = do
  now <- getCurrentTime
  pure
    SessionConfig
      { sessionId = sessionName
      , sessionDir = dir </> "session"
      , sessionLimits = limits
      , sessionDeadline = addUTCTime 3600 now
      , sessionImages = Images{imagesRun = "sha256:run", imagesProxy = "sha256:proxy"}
      , sessionLogDir = dir </> "logs"
      , sessionHostGroups = HostGroups (Map.fromList [("source", ["github.com"]), ("rust", ["index.crates.io", "static.crates.io"])])
      , sessionRepository = dir </> "repo"
      }

-- | The id of a session of review 554.
sessionName :: Text
sessionName = "554-1797095913-1"

limits :: TestLimits
limits =
  TestLimits
    { testMinutesPerReview = 60
    , testMinutesPerStep = 15
    , testPlannedRuns = 8
    , testAgentRuns = 4
    , testContainer = ContainerLimits{containerCpus = 4, containerMemoryGiB = 8, containerPids = 4096, containerTmpGiB = 2, containerLogMiB = 50}
    , testDiskGiB = 30
    }

-- | A run of a Rust repository, on the LocalNet of the given version.
planned :: Text -> Maybe Text -> PlannedRun
planned ident localnet =
  PlannedRun
    { plannedId = ident
    , plannedRepo = "example/repo"
    , plannedSha = "0123456789abcdef0123456789abcdef01234567"
    , plannedCommand = "cargo test"
    , plannedFetch = "cargo fetch"
    , plannedTest = "cargo test --offline --workspace -- --show-output"
    , plannedSources = ["source", "rust"]
    , plannedLocalnet = localnet
    , plannedSkip = Nothing
    }

-- | The runs that never started, each with the reason its record gives.
unstarted :: [RunRecord] -> [(Text, Text)]
unstarted records = [(recordId record, recordDetail record) | record <- records, isNothing (recordLog record)]

-- | The containers the session ran with @docker run@, in order, by the
-- part of their names after the session's own: @a1-fetch@.
started :: [[String]] -> [String]
started calls = [drop (length prefix) name | "docker" : "run" : "--name" : name : _ <- calls]
  where
    prefix = T.unpack (sessionNetwork (sessionTag sessionName)) <> "-"

-- | What the session made, or tried to make, and did not remove: each
-- network and container, by kind and name.
leftOver :: [[String]] -> [(String, String)]
leftOver calls = nub (mapMaybe made calls) \\ mapMaybe removed calls
  where
    made = \case
      "docker" : "network" : "create" : args | name : _ <- reverse args -> Just ("network", name)
      "docker" : verb : "--name" : name : _ | verb `elem` ["run", "create"] -> Just ("container", name)
      _ -> Nothing
    removed = \case
      ["docker", "network", "rm", "-f", name] -> Just ("network", name)
      ["docker", "rm", "--force", "--volumes", name] -> Just ("container", name)
      _ -> Nothing

-- The stand-in -------------------------------------------------------------

-- | How a command ended, as the stand-in answers it.
data Answer = Answer
  { answerExit :: Int
  , answerOut :: Text
  -- ^ What it printed.
  }

-- | A command that exited with this code after printing this.
answer :: Int -> Text -> IO Answer
answer code out = pure Answer{answerExit = code, answerOut = out}

-- | The answer to a command, by the words of its command line, when the
-- rule knows the command.
type Rule = [String] -> Maybe (IO Answer)

-- | Answer each command that starts with these words.
on :: [String] -> IO Answer -> Rule
on start reply command
  | start `isPrefixOf` command = Just reply
  | otherwise = Nothing

-- | Answer the @docker run@ of each container whose name ends with this.
container :: String -> IO Answer -> Rule
container suffix reply = \case
  "docker" : "run" : "--name" : name : _ | suffix `isSuffixOf` name -> Just reply
  _ -> Nothing

-- | Docker and the host's other commands, played by rules: the first rule
-- that knows a command answers it, and a command that no rule knows exits
-- 0 and prints nothing. The second result gives every command so far,
-- oldest first.
standIn :: [Rule] -> IO (Commands, IO [[String]])
standIn rules = do
  calls <- newIORef []
  let reply command = do
        modifyIORef' calls (command :)
        fromMaybe (answer 0 "") (listToMaybe (mapMaybe ($ command) rules))
      docker _ _ args _ logFile = do
        said <- reply ("docker" : args)
        BS.writeFile logFile (TE.encodeUtf8 (answerOut said))
        pure (Just (answerExit said), False)
      printed (Cmd program args) = do
        said <- reply (program : args)
        pure (if answerExit said == 0 then Just (T.strip (answerOut said)) else Nothing)
  pure (Commands{commandsDocker = docker, commandsOutput = printed}, reverse <$> readIORef calls)

-- | A host where everything works, and Docker answers in its own form.
healthy :: [Rule]
healthy =
  [ on ["docker", "container", "inspect"] (answer 0 "2026-12-12T17:21:40.505771366Z")
  , container "-fetch" (answer 0 "SHA=0123456789abcdef0123456789abcdef01234567\n")
  , container "-test" (answer 0 cargoPassed)
  ]

-- | What phase 1 of a Rust run printed when the crates could not be
-- fetched through the proxy.
cargoFetchFailed :: Text
cargoFetchFailed =
  T.unlines
    [ "SHA=0123456789abcdef0123456789abcdef01234567"
    , "    Updating crates.io index"
    , "warning: spurious network error (3 tries remaining): [35] SSL connect error (TLS connect error)"
    , "error: failed to get `serde` as a dependency of package `widget v0.1.0 (/w/src)`"
    ]

-- | What phase 2 of a Rust run printed when its three tests passed.
cargoPassed :: Text
cargoPassed =
  T.unlines
    [ "running 3 tests"
    , "test result: ok. 3 passed; 0 failed; 0 ignored; 0 measured; 0 filtered out; finished in 0.01s"
    , "[dfreview] /tmp has 524288 of 524288 blocks free"
    ]
