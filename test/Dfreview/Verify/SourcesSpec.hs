-- | Which pages a review with a cutoff reads.
module Dfreview.Verify.SourcesSpec (spec) where

import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Verify.Sources (Sources (..), sourcesAsOf)
import Test.Hspec

spec :: Spec
spec =
  describe "sourcesAsOf" $
    it "reads no issue, pull request or discussion of the Fund under a cutoff, and every other page as without one" $ do
      let pages asOf = traverse (sourcePage (sourcesAsOf asOf sources))
          cutoff = Just (UTCTime (fromGregorian 2026 1 6) 0)
          threads = map ("https://github.com/canton-foundation/canton-dev-fund/" <>) ["issues/42", "pull/7", "discussions/9"]
          other = "https://github.com/acme/sdk/issues/42"
      pages cutoff threads
        `shouldReturn` replicate 3 (Left "it is a page of the Fund's repository, which shows what was written after the cutoff")
      pages cutoff [other] `shouldReturn` [Left "not read"]
      pages Nothing (other : threads) `shouldReturn` replicate 4 (Left "not read")

-- | Sources that hold no file and read no page.
sources :: Sources
sources =
  Sources
    { sourceFiles = const Nothing
    , sourceFile = \_ _ -> pure Nothing
    , sourceSearch = \_ _ -> pure []
    , sourcePage = \_ -> pure (Left "not read")
    , sourceVersions = \_ _ -> pure (Right [])
    , sourceReleases = \_ -> pure (Right [])
    , sourceScan = \_ -> pure (Left "not read")
    , sourceLog = \_ -> pure Nothing
    }
