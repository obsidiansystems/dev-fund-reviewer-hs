-- | Which pages a review with a cutoff reads, and which paths the bot may
-- ask Scan for.
module Dfreview.Verify.SourcesSpec (spec) where

import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Verify.Sources (Sources (..), isScanPath, sourcesAsOf)
import Test.Hspec

spec :: Spec
spec = do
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

  describe "isScanPath" $ do
    let longest = "/v0/" <> T.replicate 296 "a"
    it "takes a versioned path of at most 300 characters, percent codes included" $
      filter (not . isScanPath) ["/v0/dso", "/v2/updates/1220ab", "/v0/entries/DSO%3A%3a1220", longest] `shouldBe` []
    it "refuses any other, such as one with a line end, a letter outside ASCII or a step up the tree in any spelling" $
      filter isScanPath ["", "/dso", "/v0/", longest <> "a", "/v0/dso\n", "@elsewhere.example/\n/v0/dso", "/v0/ds\x43e", "/v0/100%", "/v0/../a", "/v0/%2e%2E/a", "/v0/%252e%252e/a"]
        `shouldBe` []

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
