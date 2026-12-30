-- | Builds and tests of the delivered code in the test environment.
--
-- The review's jobs on GitHub never send the test host a shell command.
-- They send /what/ to run: the delivered commits, the package versions the
-- delivery report claims, and the runs the model asked for as a template
-- with arguments. The host plans the commands itself, with the code at the
-- commit the Fund pins.
module Dfreview.Types.Sandbox
  ( Network (..)
  , networkWords
  , RunTemplate (..)
  , QueuedRun (..)
  , queuedIdOf
  , ownIdOf
  , subjectOf
  , Plan (..)
  , PlannedRun (..)
  , Rerun (..)
  , RunRecord (..)
  , runText
  , LogFile (..)
  , SandboxResult (..)
  , Signature (..)
  , Signed (..)
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Dfreview.Json (enumOptions, recordOptions, sha1Hex)
import Dfreview.Types.Check (Status, TestCounts, testWords)
import Dfreview.Types.Claim (PackageVersion)
import Dfreview.Types.Milestone (Target (..))
import GHC.Generics (Generic)

-- | What a phase of a run could reach.
data Network
  = -- | The approved package sources, through the proxy: every fetch phase.
    PackageSources
  | -- | No network at all: a build-and-test phase, unless it is on LocalNet.
    Offline
  | -- | The review's own LocalNet and nothing else.
    Localnet
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Network where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON Network where parseJSON = genericParseJSON (enumOptions "" '-')

-- | The network that a run had in the phase that it ended in, in the
-- comment's words. Those of a fetch name the phase too, since the command
-- named before them is often that of the tests, which then never started.
networkWords :: Network -> Text
networkWords = \case
  PackageSources -> "in the step that fetches its dependencies, with access to approved package sources only"
  Offline -> "with no network"
  Localnet -> "on the review's LocalNet"

-- | The commands the model may ask for. Each is a fixed command line that
-- takes a few checked arguments ("Dfreview.Sandbox.Templates").
data RunTemplate
  = NodeScript
  | CargoTest
  | CargoBuild
  | CargoRun
  | GoTest
  | Pytest
  | DamlTest
  | DamlBuild
  | DamlScript
  | MavenTest
  | GradleTest
  | SbtTask
  | CabalTest
  | MakeTarget
  | RepoScript
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON RunTemplate where toJSON = genericToJSON (enumOptions "" '_')
instance FromJSON RunTemplate where parseJSON = genericParseJSON (enumOptions "" '_')

-- | A run the model asked for.
data QueuedRun = QueuedRun
  { queuedId :: Text
  -- ^ @a1@, @a2@, ...
  , queuedRepo :: Text
  , queuedTemplate :: RunTemplate
  , queuedArgs :: [Text]
  , queuedLocalnet :: Bool
  , queuedEnv :: [(Text, Text)]
  -- ^ Variables of the run's own that get the value of a variable of
  -- @localnet.env@: @(\"LEDGER_HOST\", \"LOCALNET_APP_PROVIDER_GRPC_URL\")@.
  -- Only a run on LocalNet has any.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON QueuedRun where toJSON = genericToJSON (recordOptions "queued")
instance FromJSON QueuedRun where parseJSON = genericParseJSON (recordOptions "queued")

-- | The 'queuedId' of the @n@th run the model asks for: @a1@, @a2@, ...
queuedIdOf :: Int -> Text
queuedIdOf n = T.pack ("a" <> show n)

-- | The id of a run that the review makes by itself: the kind of its
-- subject and the start of the subject's digest, such as @repo-1a2b3c4d@.
ownIdOf :: Text -> Text -> Text
ownIdOf kind subject = kind <> "-" <> T.take 8 (sha1Hex (TE.encodeUtf8 subject))

-- | What a run of a delivered repository names as its subject: the
-- repository at its commit, @owner\/name at sha@.
subjectOf :: Target -> Text
subjectOf target = targetRepo target <> " at " <> targetSha target

-- | What a review asks the test host to run. The host's result names the
-- plan by its digest, so a result made for another review, or another
-- attempt of this one, is not taken for this one.
data Plan = Plan
  { planIssue :: Int
  , planRun :: Int
  , planAttempt :: Int
  , planDeadline :: UTCTime
  -- ^ No step starts after it.
  , planTargets :: [Target]
  , planPackages :: [PackageVersion]
  -- ^ The package versions the delivery report claims, as MS-VERSION
  -- reads them.
  , planQueued :: [QueuedRun]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Plan where toJSON = genericToJSON (recordOptions "plan")
instance FromJSON Plan where parseJSON = genericParseJSON (recordOptions "plan")

-- | Whether a run of the delivery runs once more on LocalNet, when its
-- failed tests needed what one can give.
data Rerun
  = -- | It does, on a LocalNet of this Splice version.
    RerunOn Text
  | -- | It does not, for this reason.
    NoRerun Text
  deriving stock (Eq, Show, Generic)

instance ToJSON Rerun
instance FromJSON Rerun

-- | One run as the host planned it: a shell command for each of its containers.
data PlannedRun = PlannedRun
  { plannedId :: Text
  , plannedRepo :: Text
  , plannedSha :: Text
  , plannedCommand :: Text
  -- ^ The project's own command, as the comment shows it: @cargo test@. The
  -- variables that a run on LocalNet sets stand before it.
  , plannedFetch :: Text
  -- ^ Phase 1, through the proxy: clone at the commit, or make an empty
  -- project, and download dependencies without running their scripts.
  , plannedPackages :: Text
  -- ^ Between the phases, with no route out and in a step of its own: build
  -- the packages that phase 1 downloaded, or the project's own. Empty when
  -- phase 2 does that.
  , plannedTest :: Text
  -- ^ Phase 2, with no route out: build and test.
  , plannedSources :: [Text]
  -- ^ The groups of approved hosts phase 1 may reach: @npm@, @rust@.
  , plannedLocalnet :: Maybe Text
  -- ^ The Splice version of the LocalNet that phase 2 runs on, if any.
  , plannedRerun :: Maybe Rerun
  -- ^ Only a run that the review makes by itself has one.
  , plannedMembers :: [Text]
  -- ^ The packages of a Rust workspace that a rerun may leave out when they do
  -- not build, by names that are safe in a command. Only a run that the review
  -- makes by itself has them.
  , plannedSkip :: Maybe Text
  -- ^ Why the run is not started at all, if it is not: for example a
  -- project that needs a toolchain the test environment does not have.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON PlannedRun where toJSON = genericToJSON (recordOptions "planned")
instance FromJSON PlannedRun where parseJSON = genericParseJSON (recordOptions "planned")

-- | What became of one run.
data RunRecord = RunRecord
  { recordId :: Text
  , recordRepo :: Text
  , recordSha :: Text
  , recordCommand :: Text
  , recordStatus :: Status
  -- ^ 'Dfreview.Types.Check.Unverified' when the run could not show
  -- anything of the delivery: a time limit, a missing tool, no network.
  , recordDetail :: Text
  -- ^ One sentence: how it ended.
  , recordExit :: Maybe Int
  , recordTimedOut :: Bool
  , recordNetwork :: Network
  -- ^ What the phase that ran last could reach. A record that an older build
  -- wrote never has 'PackageSources', also for a run that ended in its fetch.
  , recordTests :: Maybe TestCounts
  -- ^ What 'Dfreview.Sandbox.Output.recordedCounts' reads in its log.
  , recordLog :: Maybe LogFile
  -- ^ 'Nothing' for a run that never started, or whose log could not be
  -- written.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON RunRecord where toJSON = genericToJSON (recordOptions "record")
instance FromJSON RunRecord where parseJSON = genericParseJSON (recordOptions "record")

-- | How a run ended, in the comment's words: its exit, whether its time
-- limit ended it, and its test counts. With no counts, a run that reported no
-- error says that it built and tested nothing, if it ended with its fetch, or
-- that its test command printed none. A run's line, the summary of its
-- @RUN_RESULT@ claim and the messages to the model use these words.
runText :: RunRecord -> Text
runText record = end <> (if recordTimedOut record then ", timed out" else "") <> counts
  where
    end = case recordExit record of
      Just n -> "exit " <> T.pack (show n)
      Nothing -> "no exit code"
    counts = case recordTests record of
      Just tests -> ", " <> testWords tests
      Nothing
        | recordExit record /= Just 0 -> ""
        | recordNetwork record == PackageSources -> ", nothing was built or tested"
        | testCommand -> ", no test was counted"
        | otherwise -> ""
    -- the exit is that of the last command, where a script or a target stands
    -- in quotes, as in @npm run 'test:e2e'@ or sbt's @'core/test'@
    testCommand = any isTest (T.split (`elem` (" ':/" :: String)) (snd (T.breakOnEnd "&& " (recordCommand record))))
    isTest word = word == "test" || word == "pytest"

-- | A log the host kept, by name, with the digest it signed.
data LogFile = LogFile
  { logName :: Text
  , logBytes :: Int
  , logSha256 :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON LogFile where toJSON = genericToJSON (recordOptions "log")
instance FromJSON LogFile where parseJSON = genericParseJSON (recordOptions "log")

-- | The test host's answer to a plan.
data SandboxResult = SandboxResult
  { resultPlanSha256 :: Text
  , resultIssue :: Int
  , resultRun :: Int
  , resultRuns :: [RunRecord]
  , resultNotes :: [Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON SandboxResult where toJSON = genericToJSON (recordOptions "result")
instance FromJSON SandboxResult where parseJSON = genericParseJSON (recordOptions "result")

data Signature = Signature
  { signatureKey :: Text
  -- ^ The id of the host key: the first 16 hex characters of the sha256
  -- of the public key's bytes.
  , signatureValue :: Text
  -- ^ Ed25519 over the payload, in base64.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Signature where toJSON = genericToJSON (recordOptions "signature")
instance FromJSON Signature where parseJSON = genericParseJSON (recordOptions "signature")

-- | @sandbox.json@: the result as the exact text that was signed.
data Signed = Signed
  { signedPayload :: Text
  -- ^ A 'SandboxResult' as JSON.
  , signedSignature :: Maybe Signature
  -- ^ 'Nothing' for a result made outside the test host, which a review
  -- on GitHub never uses.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Signed where toJSON = genericToJSON (recordOptions "signed")
instance FromJSON Signed where parseJSON = genericParseJSON (recordOptions "signed")
