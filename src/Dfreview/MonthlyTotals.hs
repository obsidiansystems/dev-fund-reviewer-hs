-- | The reviews, builds and model spend of each month, added up from the
-- manifests of its runs and held to the limits of a month. Above one of them
-- a re-scope with the committee is due. This only counts: no review stops at
-- these limits.
module Dfreview.MonthlyTotals
  ( runsByMonth
  , costLines
  , readManifests
  ) where

import Data.Either (partitionEithers)
import Data.List (partition, sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (dayPeriod, utctDay)
import Data.Time.Calendar.Month (Month)
import Dfreview.Artifact qualified as Artifact
import Dfreview.Config.Limits (MonthLimits (..))
import Dfreview.Json (readJsonFile)
import Dfreview.Sandbox.Localnet.Tree (treeFiles)
import Dfreview.Text (plural)
import Dfreview.Types.Artifacts (Manifest (..), spendUsd)
import Dfreview.Types.Run (Mode (..), RunInfo (..))
import Numeric (showFFloat)
import System.FilePath (splitDirectories, takeFileName, (</>))

-- | The runs that started in each UTC month. One that was started again
-- counts once, by the manifest it wrote last. A run on a person's machine
-- takes the time as its id, so runs of two issues may share one.
runsByMonth :: [Manifest] -> Map Month [Manifest]
runsByMonth manifests = Map.fromListWith (<>) [(startedIn (manifestRun m), [m]) | m <- Map.elems lastOfRun]
  where
    -- the map keeps the last of two equal keys
    lastOfRun = Map.fromList [((manifestIssue m, runId (manifestRun m)), m) | m <- sortOn manifestFinishedAt manifests]
    startedIn = dayPeriod . utctDay . runAt

-- | What @dfreview costs@ prints: every month, or the one asked for, and then
-- the manifests that could not be read. Such a manifest tells no month, so it
-- is named also when one month was asked for.
costLines :: MonthLimits -> Maybe Month -> [Either Text Manifest] -> [Text]
costLines limits asked found
  | null found = ["There is no manifest.json to add up."]
  | otherwise = Map.foldMapWithKey (monthLines limits) months <> unreadLines
  where
    (unread, manifests) = partitionEithers found
    byMonth = runsByMonth manifests
    months = maybe byMonth (\month -> Map.singleton month (Map.findWithDefault [] month byMonth)) asked
    unreadLines
      | null unread = []
      | otherwise = under ("The totals lack " <> plural (length unread) "manifest" <> " that could not be read:") unread

-- | One month: its reviews, builds and model spend, each beside its limit,
-- and then the same three for the reviews of each outcome. Every run counts
-- as a review but a measurement, which has a line of its own, since question
-- 24 of @docs/committee-questions-m1.md@ asks whether it counts.
monthLines :: MonthLimits -> Month -> [Manifest] -> [Text]
monthLines limits month runs =
  under (T.pack (show month)) (besideLimits <> Map.foldMapWithKey outcomeLine byOutcome <> measurementLine)
  where
    (measurements, reviews) = partition ((== Measure) . runMode . manifestRun) runs
    besideLimits =
      [ "reviews: " <> beside count (monthReviews limits) (length reviews)
      , "builds: " <> beside count (monthBuilds limits) (buildsOf reviews)
      , "model spend: " <> beside dollars (monthModelUsd limits) (spendOf reviews)
      ]
    count = T.pack . show
    byOutcome = Map.fromListWith (<>) [(manifestOutcome review, [review]) | review <- reviews]
    outcomeLine outcome ended = [outcome <> ": " <> amounts ended]
    measurementLine = ["measurement, not in the totals: " <> amounts measurements | not (null measurements)]

-- | A heading, and its lines indented below it.
under :: Text -> [Text] -> [Text]
under heading rows = heading : map ("  " <>) rows

-- | An amount beside its limit, each in the words given for an amount.
beside :: Ord a => (a -> Text) -> a -> a -> Text
beside inWords limit amount
  | amount > limit = placed "above" <> ", so a re-scope with the committee is due"
  | otherwise = placed "within"
  where
    placed position = inWords amount <> ", " <> position <> " the limit of " <> inWords limit

-- | @2 runs, 5 builds, USD 12.50@
amounts :: [Manifest] -> Text
amounts runs = T.intercalate ", " [plural (length runs) "run", plural (buildsOf runs) "build", dollars (spendOf runs)]

-- | The builds of some runs together.
buildsOf :: [Manifest] -> Int
buildsOf = sum . map manifestBuilds

-- | What the model passes of some runs cost together, in US dollars.
spendOf :: [Manifest] -> Double
spendOf = sum . map (spendUsd . manifestSpend)

-- | @USD 12.50@
dollars :: Double -> Text
dollars usd = "USD " <> T.pack (showFFloat (Just 2) usd "")

-- | The @manifest.json@ of each run below a folder, in the order of the paths,
-- or the path and the reason of one that does not decode. @gh run download@
-- leaves a folder for each run, and may leave one in it for each artifact. A
-- review on a person's machine leaves the delivered code in its run folder too,
-- under @workspace@, and a @manifest.json@ in there is not a run's.
readManifests :: FilePath -> IO [Either Text Manifest]
readManifests dir = do
  files <- treeFiles dir
  mapM (readJsonFile . (dir </>)) (sort (filter isManifest files))
  where
    isManifest path =
      takeFileName path == Artifact.fileName Artifact.Manifest
        && "workspace" `notElem` splitDirectories path
