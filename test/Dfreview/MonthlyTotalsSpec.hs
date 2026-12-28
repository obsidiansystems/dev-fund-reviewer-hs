-- | Tests of the monthly totals: the month of a run, the lines that hold a
-- month to its limits, and the manifests below a folder.
module Dfreview.MonthlyTotalsSpec (spec, costing) where

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime, dayPeriod, fromGregorian)
import Data.Time.Calendar.Month (Month)
import Dfreview.Config.Limits (MonthLimits (..))
import Dfreview.Json (encodePretty)
import Dfreview.MonthlyTotals
import Dfreview.Types.Artifacts (Manifest (..), PassCost (..), Spend (..), noSpend)
import Dfreview.Types.Run (BotInfo (..), Mode (..), RunInfo (..), Trigger (..))
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

-- | The two months of the examples.
november, december :: Month
november = dayPeriod (fromGregorian 2026 11 1)
december = dayPeriod (fromGregorian 2026 12 1)

-- | A posted review with two builds and two model passes. It started in the
-- last second of November and ended in December.
review :: Manifest
review =
  Manifest
    { manifestIssue = 12
    , manifestRun =
        RunInfo
          { runId = 1
          , runAttempt = 1
          , runAt = UTCTime (fromGregorian 2026 11 30) 86399
          , runTrigger = ByReport
          , runMode = Review
          , runStarter = Nothing
          , runTeamStaff = Nothing
          , runForce = False
          , runCharged = True
          , runCommentId = Nothing
          , runLocal = False
          }
    , manifestBot = BotInfo{botLogin = "bot[bot]", botCommit = "0123456789abcdef", botVersion = "0.3.0"}
    , manifestFinishedAt = UTCTime (fromGregorian 2026 12 1) 3600
    , manifestOutcome = "review-posted"
    , manifestModel = Nothing
    , manifestSpend = Spend [costing 0.5, costing 0.25]
    , manifestBuilds = 2
    , manifestArtifacts = mempty
    , manifestInstructions = mempty
    }

-- | The review of another issue, which started in the first second of
-- December.
later :: Manifest
later = review{manifestIssue = 13, manifestRun = (manifestRun review){runAt = UTCTime (fromGregorian 2026 12 1) 0}}

-- | A model pass that cost this many US dollars.
costing :: Double -> PassCost
costing usd = PassCost{passCostName = "evidence", passCostUsd = usd, passCostTurns = 3, passCostStopped = Nothing}

-- | What two such reviews reach and do not pass.
limits :: MonthLimits
limits = MonthLimits{monthReviews = 2, monthBuilds = 4, monthModelUsd = 1.5}

spec :: Spec
spec = do
  describe "runsByMonth" $ do
    it "puts a run in the UTC month in which it started, also when it ended in the next one" $
      runsByMonth [later, review] `shouldBe` Map.fromList [(november, [review]), (december, [later])]

    it "keeps of a run that was started again the manifest it wrote last" $ do
      let again = review{manifestFinishedAt = addUTCTime 3600 (manifestFinishedAt review), manifestBuilds = 5}
      map runsByMonth [[review, again], [again, review]] `shouldBe` replicate 2 (Map.singleton november [again])

    it "keeps the runs of two issues that have one id" $
      fmap length (runsByMonth [review, review{manifestIssue = 13}]) `shouldBe` Map.singleton november 2

  describe "costLines" $ do
    it "holds the reviews, builds and model spend of a month to its limits, and adds them up for each outcome" $
      costLines limits Nothing [Right review, Right review{manifestIssue = 13, manifestOutcome = "could-not-finish"}]
        `shouldBe` [ "2026-11"
                   , "  reviews: 2, within the limit of 2"
                   , "  builds: 4, within the limit of 4"
                   , "  model spend: USD 1.50, within the limit of USD 1.50"
                   , "  could-not-finish: 1 run, 2 builds, USD 0.75"
                   , "  review-posted: 1 run, 2 builds, USD 0.75"
                   ]

    it "says that a re-scope is due beside each total above its limit, and beside no other" $ do
      let free = review{manifestBuilds = 0, manifestSpend = noSpend}
          due = filter ("a re-scope with the committee is due" `T.isSuffixOf`) . costLines limits Nothing . map Right
      due [free{manifestIssue = issue} | issue <- [12, 13, 14]]
        `shouldBe` ["  reviews: 3, above the limit of 2, so a re-scope with the committee is due"]
      due [free{manifestBuilds = 5}]
        `shouldBe` ["  builds: 5, above the limit of 4, so a re-scope with the committee is due"]
      due [free{manifestSpend = Spend [costing 2]}]
        `shouldBe` ["  model spend: USD 2.00, above the limit of USD 1.50, so a re-scope with the committee is due"]

    it "gives measurements a line of their own, outside the totals" $ do
      let measurement = review{manifestRun = (manifestRun review){runMode = Measure}, manifestOutcome = "measurement"}
      costLines limits Nothing [Right measurement]
        `shouldBe` [ "2026-11"
                   , "  reviews: 0, within the limit of 2"
                   , "  builds: 0, within the limit of 4"
                   , "  model spend: USD 0.00, within the limit of USD 1.50"
                   , "  measurement, not in the totals: 1 run, 2 builds, USD 0.75"
                   ]

    it "gives every month in order, or only the one asked for, also when no run started in it" $ do
      let monthsOf asked manifests = filter (not . T.isPrefixOf " ") (costLines limits asked (map Right manifests))
      monthsOf Nothing [later, review] `shouldBe` ["2026-11", "2026-12"]
      monthsOf (Just december) [later, review] `shouldBe` ["2026-12"]
      monthsOf (Just december) [review] `shouldBe` ["2026-12"]

    it "names each manifest that could not be read, and says that the totals lack it" $
      drop 4 (costLines limits (Just december) (map Left ["1/manifest.json: not JSON", "2/manifest.json: no issue"]))
        `shouldBe` [ "The totals lack 2 manifests that could not be read:"
                   , "  1/manifest.json: not JSON"
                   , "  2/manifest.json: no issue"
                   ]

    it "says so when there is no manifest" $
      costLines limits Nothing [] `shouldBe` ["There is no manifest.json to add up."]

  describe "readManifests" $
    it "reads the manifest.json of each run at any depth, in the order of the paths, but none of the delivered code, and says why one does not decode" $
      withSystemTempDirectory "dfreview-costs" $ \dir -> do
        let put path bytes = do
              createDirectoryIfMissing True (takeDirectory (dir </> path))
              BS.writeFile (dir </> path) bytes
        put "2/dfreview-manifest/manifest.json" (encodePretty later)
        put "2/dfreview-final/final.json" "{}"
        put "1/manifest.json" (encodePretty review)
        put "1/workspace/org-app/public/manifest.json" "{}"
        put "3/manifest.json" "{}"
        found <- readManifests dir
        take 2 found `shouldBe` [Right review, Right later]
        drop 2 found `shouldSatisfy` \case
          [Left why] -> T.pack (dir </> "3/manifest.json: ") `T.isPrefixOf` why
          _ -> False
