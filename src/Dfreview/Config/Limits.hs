-- | The limits of one review, read from @config/limits.json@. They say how long
-- a review may take, how much it reads, what the test environment gives a run,
-- and what the model passes may spend. 'MonthLimits' are those of a month.
module Dfreview.Config.Limits
  ( ReviewLimits (..)
  , ReadLimits (..)
  , ContainerLimits (..)
  , TestLimits (..)
  , PassCaps (..)
  , ModelLimits (..)
  , Tolerance (..)
  , MonthLimits (..)
  , Limits (..)
  , loadLimits
  , minutesAfter
  , testsEndBy
  , hostDeadline
  ) where

import Data.Aeson (FromJSON (..), genericParseJSON)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time (UTCTime, addUTCTime)
import Dfreview.Config (Root, loadJson)
import Dfreview.Json (recordOptions)
import GHC.Generics (Generic)

data ReviewLimits = ReviewLimits
  { reviewMinutes :: Int
  , reviewRunsPerDay :: Int
  -- ^ The charged runs of one milestone issue in a UTC day.
  , reviewReviewsPerDay :: Int
  -- ^ The reviews of all issues together in a UTC day.
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ReviewLimits where parseJSON = genericParseJSON (recordOptions "review")

data ReadLimits = ReadLimits
  { readLinksPerReport :: Int
  , readReposPerReport :: Int
  , readBodyBytes :: Int
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ReadLimits where parseJSON = genericParseJSON (recordOptions "read")

data ContainerLimits = ContainerLimits
  { containerCpus :: Int
  , containerMemoryGiB :: Int
  , containerPids :: Int
  , containerTmpGiB :: Int
  , containerLogMiB :: Int
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ContainerLimits where parseJSON = genericParseJSON (recordOptions "container")

data TestLimits = TestLimits
  { testMinutesPerReview :: Int
  , testMinutesForVerdicts :: Int
  -- ^ How long before the review's deadline its tests end at the latest, so
  -- that the passes after them have this time for the verdicts.
  , testMinutesPerStep :: Int
  , testPlannedRuns :: Int
  , testAgentRuns :: Int
  , testContainer :: ContainerLimits
  , testDiskGiB :: Int
  -- ^ The size of the disk all runs of one review share.
  , testCpuMinutes :: Int
  -- ^ The CPU time that all containers of one review may use together.
  , testDownloadGiB :: Int
  -- ^ How much all runs of one review may download together.
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON TestLimits where parseJSON = genericParseJSON (recordOptions "test")

-- | What one model pass may use before it is stopped.
data PassCaps = PassCaps
  { capTurns :: Int
  , capToolCalls :: Int
  , capInputTokens :: Int
  , capOutputTokens :: Int
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON PassCaps where parseJSON = genericParseJSON (recordOptions "cap")

data ModelLimits = ModelLimits
  { modelName :: Text
  , modelUsdPerReview :: Double
  , modelMaxOutputTokens :: Int
  -- ^ The longest answer one turn may have.
  , modelContextWindow :: Int
  -- ^ How many tokens the model takes in one request and its answer together.
  , modelPasses :: Map Text PassCaps
  -- ^ By pass: @evidence@, @investigate@, @runs@, @refute@.
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ModelLimits where parseJSON = genericParseJSON (recordOptions "model")

-- | How far a change to the instructions or the model may lower the eval's
-- results before the eval gate fails it.
data Tolerance = Tolerance
  { toleranceAgreementPoints :: Double
  , toleranceFewerCaught :: Int
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON Tolerance where parseJSON = genericParseJSON (recordOptions "tolerance")

-- | What the reviews of one UTC month may add up to before a re-scope with
-- the committee is due. No review stops at these limits.
data MonthLimits = MonthLimits
  { monthReviews :: Int
  , monthBuilds :: Int
  -- ^ Runs in the test environment.
  , monthModelUsd :: Double
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON MonthLimits where parseJSON = genericParseJSON (recordOptions "month")

-- | @config/limits.json@
data Limits = Limits
  { limitsReview :: ReviewLimits
  , limitsReads :: ReadLimits
  , limitsTestEnvironment :: TestLimits
  , limitsModel :: ModelLimits
  , limitsTolerance :: Tolerance
  , limitsMonth :: MonthLimits
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON Limits where parseJSON = genericParseJSON (recordOptions "limits")

-- | @config/limits.json@.
loadLimits :: Root -> IO Limits
loadLimits root = loadJson root "config/limits.json"

-- | The time that is this many minutes after another.
minutesAfter :: Int -> UTCTime -> UTCTime
minutesAfter minutes = addUTCTime (fromIntegral (minutes * 60))

-- | When the tests of a review with this deadline end at the latest.
testsEndBy :: TestLimits -> UTCTime -> UTCTime
testsEndBy limits = minutesAfter (negate (testMinutesForVerdicts limits))

-- | Until when a review with this deadline waits for the test host: five
-- minutes after its tests end at the latest, in which the host removes the
-- session and signs the result.
hostDeadline :: TestLimits -> UTCTime -> UTCTime
hostDeadline limits = minutesAfter 5 . testsEndBy limits
