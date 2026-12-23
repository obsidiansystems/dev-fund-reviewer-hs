-- | "Dfreview.Host.Queue.Store": the file the test host keeps its plans in,
-- so that a restart keeps the waiting plans and the day's count for each
-- issue.
module Dfreview.Host.Queue.StoreSpec (spec) where

import Control.Concurrent.MVar (newMVar)
import Data.ByteString qualified as BS
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime)
import Dfreview.Host.Queue
import Dfreview.Host.Queue.Store (loadPlans, modifyAndSave, savePlans, untilSaved)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

-- A plan of an issue -------------------------------------------------------

today :: UTCTime
today = UTCTime (toEnum 0) 0

later :: Int -> UTCTime
later hours = addUTCTime (fromIntegral (hours * 3600)) today

-- | The commit of the bot that made the plans.
commit :: Text
commit = T.replicate 40 "a"

-- | A plan of an issue, in a state, taken at a time.
plan :: Text -> PlanState -> UTCTime -> PlanRecord
plan planId state acceptedAt =
  PlanRecord
    { planRecordId = planId
    , planRecordIssue = 7
    , planRecordRun = 1
    , planRecordAttempt = 1
    , planRecordBodySha256 = planId
    , planRecordCommit = Just commit
    , planRecordAcceptedAt = acceptedAt
    , planRecordState = state
    , planRecordError = case state of
        Failed -> Just "it broke"
        _ -> Nothing
    }

-- | The plan of the same issue that an attempt of a run sends.
planFrom :: Int -> Int -> PlanRequest
planFrom run attempt =
  PlanRequest
    { planRequestIssue = 7
    , planRequestRun = run
    , planRequestAttempt = attempt
    , planRequestBodySha256 = T.pack ("body" <> show run <> "-" <> show attempt)
    , planRequestCommit = Just commit
    }

somePlans :: Map Text PlanRecord
somePlans =
  Map.fromList
    [ ("queued", plan "queued" Queued (later 1))
    , ("done", plan "done" Done (later 2))
    ]

-- | Six plans of one issue of one day, taken as the host would take them.
plansOfSix :: UTCTime -> Map Text PlanRecord
plansOfSix now = go 6 Map.empty
  where
    go 0 plans = plans
    go attempt plans =
      case takePlan plans (planFrom 1 attempt) now of
        Right record -> go (attempt - 1) (Map.insert (planRecordId record) record plans)
        Left _ -> plans

-- | Whether a plan was refused for the day's limit.
refusedForLimit :: Either Text a -> Bool
refusedForLimit outcome = case outcome of
  Left problem -> "limit" `T.isInfixOf` problem
  Right _ -> False

spec :: Spec
spec = do
  describe "loadPlans" $ do
    it "reads a file that does not exist as no plans" $
      withSystemTempDirectory "dfreview-queue" $ \dir -> do
        loadPlans (dir </> "queue.json") `shouldReturn` Right Map.empty

    it "says the path of a file that is not JSON" $
      withSystemTempDirectory "dfreview-queue" $ \dir -> do
        let path = dir </> "queue.json"
        BS.writeFile path "this is not JSON"
        outcome <- loadPlans path
        case outcome of
          Left why -> why `shouldSatisfy` T.isInfixOf (T.pack path)
          Right _ -> expectationFailure "a file that is not JSON was read as plans"

  describe "savePlans" $ do
    it "reads back the plans it wrote" $
      withSystemTempDirectory "dfreview-queue" $ \dir -> do
        let path = dir </> "queue.json"
        savePlans path somePlans
        loadPlans path `shouldReturn` Right somePlans

    it "leaves no temporary file behind" $
      withSystemTempDirectory "dfreview-queue" $ \dir -> do
        let path = dir </> "queue.json"
        savePlans path somePlans
        doesFileExist (path <> ".new") `shouldReturn` False

  describe "modifyAndSave" $
    it "writes the file when the plans change, and not when they stay the same" $
      withSystemTempDirectory "dfreview-queue" $ \dir -> do
        let path = dir </> "queue.json"
        state <- newMVar Map.empty
        modifyAndSave path state (\plans -> pure (plans, ()))
        doesFileExist path `shouldReturn` False
        modifyAndSave path state (\plans -> pure (Map.union somePlans plans, ()))
        loadPlans path `shouldReturn` Right somePlans

  describe "untilSaved" $
    it "runs an action again for as long as it throws an IOException, and gives its result" $ do
      runs <- newIORef (0 :: Int)
      let save = do
            count <- atomicModifyIORef' runs (\n -> (n + 1, n + 1))
            if count < 3 then ioError (userError "the disk is full") else pure (5 :: Int)
      untilSaved 0 save `shouldReturn` 5
      readIORef runs `shouldReturn` 3

  describe "the day's limit" $
    it "survives a restart" $
      withSystemTempDirectory "dfreview-queue" $ \dir -> do
        let path = dir </> "queue.json"
            plans = plansOfSix today
        Map.size plans `shouldBe` 6
        savePlans path plans
        loaded <- loadPlans path
        case loaded of
          Left why -> expectationFailure (T.unpack why)
          Right reloaded ->
            takePlan reloaded (planFrom 2 1) today `shouldSatisfy` refusedForLimit
