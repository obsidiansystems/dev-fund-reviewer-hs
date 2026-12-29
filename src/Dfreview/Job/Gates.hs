{-# LANGUAGE ViewPatterns #-}

-- | The gates step: the committee's procedural checks, run before any
-- model call. It receives the data assembled by requirements collection
-- and returns one result per gate, plus any notes about why gates were
-- skipped.
module Dfreview.Job.Gates (GatesInput (..), collectGates, peopleOf) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Dfreview.Board (BoardRead)
import Dfreview.Config (Root)
import Dfreview.Gates (GateEnv (..), runGates)
import Dfreview.GitHub (Comment, GitHub, Issue)
import Dfreview.People (loadFundLists)
import Dfreview.Types.Gate (GateResult, gatesNotRun)
import Dfreview.Types.Milestone (ReportComment, Spec)
import Dfreview.Types.People (FundLists (..), People (..), describeListsSource)
import Dfreview.Types.Writes (StartArtifact (..))

-- | The data the gates step receives from the orchestrator.
data GatesInput = GatesInput
  { giRoot :: Root
  , giGitHub :: GitHub
  , giStart :: StartArtifact
  , giIssue :: Issue
  , giBoard :: Maybe BoardRead
  , giComments :: [Comment]
  , giSpec :: Spec
  , giReports :: [ReportComment]
  }

-- | Run every gate against the issue as it stands now. A measurement with
-- a cutoff skips all gates and returns a note explaining why: the gates
-- read the live issue, so they have no meaningful answer for a past-dated
-- review.
collectGates :: GatesInput -> IO ([GateResult], [Text])
collectGates (giStart -> startAsOf -> Just _) = pure ([], [gatesNotRun])
collectGates GatesInput{giRoot, giGitHub, giStart, giIssue, giBoard, giComments, giSpec, giReports} = do
  (people, peopleNotes) <- readPeople giRoot giGitHub
  results <-
    runGates
      GateEnv
        { gateRoot = giRoot
        , gateGitHub = giGitHub
        , gateIssue = giIssue
        , gateBoard = giBoard
        , gateComments = giComments
        , gateSpec = giSpec
        , gateDelivery = giReports
        , gateChampions = startChampions giStart
        , gateGrantees = startGrantees giStart
        , gatePeople = people
        }
  pure (results, peopleNotes)

-- | The people lists the gates read, and the notes about them.
readPeople :: Root -> GitHub -> IO (People, [Text])
readPeople root gitHub = peopleOf <$> loadFundLists root gitHub

-- | The people lists the gates read; when one cannot be read, empty lists
-- and a note saying so. An empty list is said too, since a gate that names no
-- one is the difference between a champion who is not listed and no list at
-- all, and a reader cannot tell them apart from the verdict alone.
peopleOf :: Either Text FundLists -> (People, [Text])
peopleOf = \case
  Right lists -> (listsPeople lists, [noReviewers lists | Map.null (peopleByLogin (listsPeople lists))])
  Left why -> (People Map.empty, ["The people lists could not be read, so the gates ran with no listed reviewer: " <> why])
  where
    noReviewers lists =
      "No reviewer was listed in "
        <> describeListsSource (listsSource lists)
        <> ", so a champion the board names cannot be matched to a login."
