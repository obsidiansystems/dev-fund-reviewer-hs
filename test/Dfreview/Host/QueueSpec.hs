-- | The pure rules of "Dfreview.Host.Queue": the daily limit, one plan per
-- run attempt, the worker's order, and the names a signed result lets the
-- log route serve.
module Dfreview.Host.QueueSpec (spec, logFile, run, result) where

import Data.Aeson (eitherDecode, encode)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime)
import Dfreview.Host.Queue
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Sandbox (LogFile (..), Network (..), RunRecord (..), SandboxResult (..))
import Test.Hspec

-- A day and the plans of it ------------------------------------------------

today :: UTCTime
today = UTCTime (toEnum 0) 0

later :: Int -> UTCTime
later hours = addUTCTime (fromIntegral (hours * 3600)) today

-- | The commit the host was built from, and another.
here, there :: Text
here = T.replicate 40 "a"
there = T.replicate 40 "b"

-- | A plan of an issue, taken at a time, with an id of its own, made by
-- the bot at the host's commit.
taken :: Text -> Int -> UTCTime -> PlanRecord
taken planId issue acceptedAt =
  PlanRecord
    { planRecordId = planId
    , planRecordIssue = issue
    , planRecordRun = 1
    , planRecordAttempt = 1
    , planRecordBodySha256 = planId
    , planRecordCommit = Just here
    , planRecordAcceptedAt = acceptedAt
    , planRecordState = Queued
    , planRecordError = Nothing
    }

-- | A plan of issue 7 from a run the host took no plan of, made by the bot
-- at the host's commit.
newPlan :: PlanRequest
newPlan =
  PlanRequest
    { planRequestIssue = 7
    , planRequestRun = 2
    , planRequestAttempt = 1
    , planRequestBodySha256 = "new-body"
    , planRequestCommit = Just here
    }

plansWith :: [PlanRecord] -> Map.Map Text PlanRecord
plansWith records = Map.fromList [(planRecordId r, r) | r <- records]

dayOfSix :: Map.Map Text PlanRecord
dayOfSix = plansWith [taken (T.pack ("plan" <> show n)) 7 (later n) | n <- [1 .. 6 :: Int]]

-- A result and one of its runs ---------------------------------------------

logFile :: LogFile
logFile = LogFile{logName = "run-1.log", logBytes = 5, logSha256 = "abc"}

run :: Maybe LogFile -> RunRecord
run logged =
  RunRecord
    { recordId = "run-1"
    , recordRepo = "owner/repo"
    , recordSha = "0123456789abcdef0123456789abcdef01234567"
    , recordCommand = "cargo test"
    , recordStatus = Pass
    , recordDetail = "it ended"
    , recordExit = Just 0
    , recordTimedOut = False
    , recordNetwork = Offline
    , recordTests = Nothing
    , recordLog = logged
    }

result :: SandboxResult
result =
  SandboxResult
    { resultPlanSha256 = "plan"
    , resultIssue = 7
    , resultRun = 1
    , resultRuns = [run (Just logFile), run Nothing]
    , resultNotes = []
    }

spec :: Spec
spec = do
  describe "takePlan" $ do
    it "takes a plan of an issue with room in the day" $
      takePlan dayOfSix newPlan{planRequestIssue = 8} (later 7)
        `shouldBe` Right (taken "new-body" 8 (later 7)){planRecordRun = 2}

    it "refuses a seventh plan of one issue on one day" $
      takePlan dayOfSix newPlan (later 7) `shouldSatisfy` isLeftWith "limit"

    it "counts the day in UTC: yesterday's plans leave room today" $ do
      let yesterday = plansWith [taken (T.pack ("plan" <> show n)) 7 (addUTCTime (-86400) today) | n <- [1 .. 6 :: Int]]
      takePlan yesterday newPlan (later 7) `shouldSatisfy` isRight

    it "gives the same body of the same run attempt the plan it took first" $ do
      let plans = plansWith [taken "plan1" 7 (later 1)]
          samePlan = newPlan{planRequestRun = 1, planRequestBodySha256 = "plan1"}
          first = case takePlan plans samePlan (later 1) of
            Left problem -> problem
            Right record -> planRecordId record
      takePlan plans samePlan (later 9) `shouldSatisfy` either (const False) ((== first) . planRecordId)

    it "refuses another body for a run attempt that sent one" $
      takePlan (plansWith [taken "plan1" 7 (later 1)]) newPlan{planRequestRun = 1} (later 2)
        `shouldSatisfy` isLeftWith "already sent"

  describe "startNext" $ do
    it "has nothing to run when no plan waits" $ do
      startNext Map.empty `shouldBe` (Map.empty, Nothing)

    it "marks the waiting plan it took first as running" $ do
      let first = taken "first" 7 (later 1)
          second = taken "second" 7 (later 2)
          (plans, next) = startNext (plansWith [second, first])
      fmap planRecordId next `shouldBe` Just "first"
      fmap planRecordState (Map.lookup "first" plans) `shouldBe` Just Running
      fmap planRecordState (Map.lookup "second" plans) `shouldBe` Just Queued

  describe "finishPlan" $ do
    it "marks a plan done when it wrote its result" $ do
      let plans = finishPlan "first" Nothing (plansWith [taken "first" 7 (later 1)])
      fmap planRecordState (Map.lookup "first" plans) `shouldBe` Just Done

    it "marks a failed plan with the reason it gave" $ do
      let plans = finishPlan "first" (Just "it broke") (plansWith [taken "first" 7 (later 1)])
      fmap planRecordState (Map.lookup "first" plans) `shouldBe` Just Failed
      fmap planRecordError (Map.lookup "first" plans) `shouldBe` Just (Just "it broke")

  describe "afterRestart" $ do
    it "fails a plan that was running, with the reason it gives" $ do
      let running = (taken "running" 7 (later 1)){planRecordState = Running}
          plans = afterRestart (Just here) (plansWith [running])
      fmap planRecordState (Map.lookup "running" plans) `shouldBe` Just Failed
      fmap planRecordError (Map.lookup "running" plans)
        `shouldBe` Just (Just "The test host restarted while this plan ran.")

    it "leaves a queued plan of its own commit, and done and failed plans of another, unchanged" $ do
      let plans =
            plansWith
              [ taken "queued" 7 (later 1)
              , (taken "done" 7 (later 2)){planRecordState = Done, planRecordCommit = Just there}
              , (taken "failed" 7 (later 3)){planRecordState = Failed, planRecordError = Just "it broke", planRecordCommit = Just there}
              ]
      afterRestart (Just here) plans `shouldBe` plans

    it "fails a queued plan of another commit, with the reason it gives" $ do
      let plans = afterRestart (Just here) (plansWith [(taken "older" 7 (later 1)){planRecordCommit = Just there}])
      fmap planRecordState (Map.lookup "older" plans) `shouldBe` Just Failed
      fmap planRecordError (Map.lookup "older" plans)
        `shouldBe` Just (Just "The test host restarted at another commit of the bot while this plan waited.")

    it "fails a queued plan when it or the host names no commit" $ do
      let unnamed = plansWith [(taken "queued" 7 (later 1)){planRecordCommit = Nothing}]
      fmap planRecordState (Map.lookup "queued" (afterRestart (Just here) unnamed)) `shouldBe` Just Failed
      fmap planRecordState (Map.lookup "queued" (afterRestart Nothing (plansWith [taken "queued" 7 (later 1)]))) `shouldBe` Just Failed
      fmap planRecordState (Map.lookup "queued" (afterRestart Nothing unnamed)) `shouldBe` Just Failed

  describe "forget" $ do
    it "drops a done plan accepted 31 days ago" $
      Map.lookup "old" (forget today (plansWith [doneAgo 31]))
        `shouldBe` Nothing

    it "keeps a done plan accepted 29 days ago" $ do
      let plans = plansWith [doneAgo 29]
      Map.lookup "old" (forget today plans) `shouldBe` Map.lookup "old" plans

    it "keeps a queued plan accepted 31 days ago" $ do
      let plans = plansWith [(doneAgo 31){planRecordState = Queued, planRecordError = Nothing}]
      Map.lookup "old" (forget today plans) `shouldBe` Map.lookup "old" plans

  describe "foldersOfNoPlan" $ do
    let hex = T.replicate 32
        old state planId = (doneAgo 31){planRecordId = planId, planRecordState = state}

    it "names a folder that has a plan's id and is of no plan the host keeps" $
      foldersOfNoPlan (plansWith [taken (hex "a") 7 today]) [hex "a", hex "b", "notes", "queue.json"] `shouldBe` [hex "b"]

    it "names the folder of an old plan when it is done, not while it waits or runs" $ do
      let plans = plansWith [old Queued (hex "a"), old Running (hex "b"), old Done (hex "c")]
      foldersOfNoPlan (forget today plans) (Map.keys plans) `shouldBe` [hex "c"]

  describe "journalLines" $ do
    let plans = plansWith [taken "1425plan" 7 today]

    it "names a new plan by its issue, run and attempt, and says nothing of an unchanged one" $
      journalLines plans (plansWith [taken "1425plan" 7 today, (taken "another" 8 today){planRecordRun = 2}])
        `shouldBe` ["the plan of issue 8, run 2, attempt 1: queued"]

    it "gives the first line of why a plan failed, without the plan's id" $
      journalLines plans (finishPlan "1425plan" (Just "plans/1425plan/body: no such file\nat line 7") plans)
        `shouldBe` ["the plan of issue 7, run 1, attempt 1: failed: plans/<id>/body: no such file"]

  describe "its JSON" $
    it "reads back a record in every state, with the commit of the bot that made it and without" $
      sequence_ [roundTrips state commit | state <- [Queued, Running, Done, Failed], commit <- [Just here, Nothing]]

  describe "servableLog" $ do
    it "serves a file the result names" $
      fmap logName (servableLog result "run-1.log") `shouldBe` Just "run-1.log"

    it "serves no file the result does not name" $
      servableLog result "another.log" `shouldBe` Nothing

-- | A done plan of an issue, accepted a number of days before 'today'.
doneAgo :: Int -> PlanRecord
doneAgo days =
  (taken "old" 7 (addUTCTime (fromIntegral (negate (days * 86400))) today))
    { planRecordState = Done
    }

-- | A record of the given state and commit as JSON, read back as the
-- record.
roundTrips :: PlanState -> Maybe Text -> Expectation
roundTrips state commit = do
  let record =
        (taken "1425plan" 7 (later 1))
          { planRecordState = state
          , planRecordError = reasonOf state
          , planRecordCommit = commit
          }
  eitherDecode (encode record) `shouldBe` Right record
  where
    reasonOf Failed = Just "it broke"
    reasonOf _ = Nothing

isLeftWith :: Text -> Either Text a -> Bool
isLeftWith word outcome = case outcome of
  Left problem -> word `T.isInfixOf` problem
  Right _ -> False

isRight :: Either Text a -> Bool
isRight = either (const False) (const True)
