-- | The gates step: the committee's procedural checks, run before any
-- model call. It receives the data assembled by requirements collection
-- and returns one result per gate, plus any notes about why gates were
-- skipped.
module Dfreview.Job.Gates (collectGates) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Dfreview.Gates (GateEnv (..), runGates)
import Dfreview.GitHub (Comment (..), Issue (..))
import Dfreview.Job.Env (Env (..))
import Dfreview.People (loadFundLists)
import Dfreview.Types.Gate (GateResult)
import Dfreview.Types.Milestone (ReportComment, Spec)
import Dfreview.Types.People (FundLists (..), People (..))
import Dfreview.Types.Writes (StartArtifact (..))

-- | Run every gate against the issue as it stands now. A measurement with
-- a cutoff skips all gates and returns a note explaining why: the gates
-- read the live issue, so they have no meaningful answer for a past-dated
-- review.
collectGates :: Env -> StartArtifact -> Issue -> [Comment] -> Spec -> [ReportComment] -> IO ([GateResult], [Text])
collectGates env start issue comments spec reports = case startAsOf start of
  Just _ ->
    pure
      ( []
      , ["The gates are not run for a measurement with a cutoff, since they read the issue as it is now."]
      )
  Nothing -> do
    (people, peopleNotes) <- readPeople env
    results <-
      runGates
        GateEnv
          { gateRoot = envRoot env
          , gateGitHub = envGitHub env
          , gateIssue = issue
          , gateComments = comments
          , gateSpec = spec
          , gateDelivery = reports
          , gateChampions = startChampions start
          , gateGrantees = startGrantees start
          , gatePeople = people
          }
    pure (results, peopleNotes)

-- | The people lists the gates read; when one cannot be read, empty lists
-- and a note saying so.
readPeople :: Env -> IO (People, [Text])
readPeople env = do
  answer <- loadFundLists (envGitHub env)
  pure $ case answer of
    Right lists -> (listsPeople lists, [])
    Left why ->
      ( People Map.empty
      , ["The people lists could not be read, so the gates ran with no listed reviewer: " <> why]
      )
