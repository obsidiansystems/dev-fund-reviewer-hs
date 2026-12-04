-- | STUB
module Dfreview.Verify.Sources (Sources (..), Release (..), Facts (..), liveSources) where

import Data.Aeson (Value)
import Data.Text (Text)
import Data.Time (UTCTime)
import Dfreview.Config (ThirdParties)
import Dfreview.GitHub (GitHub)
import Dfreview.Http (Http)
import Dfreview.Registry (Published)
import Dfreview.Types.Check (Check)
import Dfreview.Types.Claim (Ecosystem)
import Dfreview.Types.Milestone (Context)
import Dfreview.Types.Sandbox (RunRecord)
import Dfreview.Workspace (Hit)

data Release = Release {releaseTag :: Text, releaseAt :: Maybe UTCTime, releaseIsRelease :: Bool}
  deriving stock (Eq, Show)

-- | Every way the claim checker reads the world. Tests give canned answers.
data Sources = Sources
  { sourceFiles :: Text -> Maybe [FilePath]
  , sourceFile :: Text -> FilePath -> IO (Maybe Text)
  , sourceSearch :: Text -> Text -> IO [Hit]
  , sourcePage :: Text -> IO (Either Text Text)
  , sourceVersions :: Ecosystem -> Text -> IO (Either Text [Published])
  , sourceReleases :: Text -> IO (Either Text [Release])
  , sourceScan :: Text -> IO (Either Text Value)
  , sourceLog :: Text -> IO (Maybe Text)
  -- ^ A run's log, by the name its record gives, when its bytes have the digest the host signed.
  }

-- | What a review already knows, which claims may point into.
data Facts = Facts
  { factsContext :: Context
  , factsChecks :: [Check]
  , factsRuns :: [RunRecord]
  , factsThirdParties :: ThirdParties
  }

-- | Sources that read GitHub, the web, the registries, the delivered code on disk, Scan (when @DFREVIEW_SCAN_URL@ is set)
-- and the logs folder of a run folder. Each answer is read once and remembered.
liveSources :: GitHub -> Http -> FilePath -> Facts -> IO Sources
liveSources = error "stub"
