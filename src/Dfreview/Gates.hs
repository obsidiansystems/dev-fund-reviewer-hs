-- | The gate script: the committee's gates, run before any model call.
--
-- @runGates@ reads @config/gates.yml@, which the committee edits by pull
-- request, and runs each listed gate in the file's order. A gate never
-- stops a review: it reports pass, flag or unknown, with the sentences and
-- links the review shows. An unknown gate id, settings the gate cannot
-- read, or a read from GitHub that fails give unknown; the run never
-- throws.
module Dfreview.Gates
  ( GateEnv (..)
  , runGates
  ) where

import Control.Exception (SomeException, try)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time.Clock (UTCTime)
import Dfreview.Board (BoardRead)
import Dfreview.Board.GitHub (readForGates)
import Dfreview.Config (Root, loadBoardConfig, rootFile)
import Dfreview.Gates.Champion (ChampionFacts (..), championGate, commentSigns)
import Dfreview.Gates.Config (GateEntry (..), GateList (..), knownGateIds, knownGateTitle, parseGateList)
import Dfreview.Gates.Deps (depsGate)
import Dfreview.Gates.Deps.Find (findLinkedPrs, findPriorRefs)
import Dfreview.Gates.Deps.Settings (compileDepsSettings)
import Dfreview.Gates.Deps.Types (DepsFacts (..), DepsSettings (..), PriorRef)
import Dfreview.Gates.Facts (readBlockers, readLinkedPrs, readOpenPulls, readPriors, readProposalLabels, sectionTextOf)
import Dfreview.Gates.Vote (voteGate)
import Dfreview.Gates.Vote.Types (VoteFacts (..))
import Dfreview.GitHub (Comment, GitHub, Issue (..))
import Dfreview.Text (failureLine)
import Dfreview.Types.Gate (GateResult (..), unknownGate)
import Dfreview.Types.Milestone (Criterion (..), ReportComment, Spec (..), reportTime)
import Dfreview.Types.People (People)
import System.Directory (doesFileExist)

data GateEnv = GateEnv
  { gateRoot :: Root
  , gateGitHub :: GitHub
  , gateIssue :: Issue
  , gateBoard :: Maybe BoardRead
  -- ^ The board as an earlier job read it. The gates read it themselves
  -- when no job did.
  , gateComments :: [Comment]
  , gateSpec :: Spec
  , gateDelivery :: [ReportComment]
  , gateChampions :: [Text]
  , gateGrantees :: [Text]
  , gatePeople :: People
  }

-- | Run every gate of @config/gates.yml@, in its order. A gate never
-- throws: what it cannot read gives unknown.
runGates :: GateEnv -> IO [GateResult]
runGates env = do
  listed <- readGateList (gateRoot env)
  case listed of
    Left why ->
      pure
        [ unknownGate
            "gate-list"
            "Gate list"
            ("The gate list could not be read: " <> why)
        ]
    Right list -> mapM (runEntry env) (markRepeats (gateListGates list))

-- | The gate list, as text or why the file could not be read.
readGateList :: Root -> IO (Either Text GateList)
readGateList root = do
  let path = rootFile root "config/gates.yml"
  present <- doesFileExist path
  if not present
    then pure (Left ("the file " <> T.pack path <> " is not there"))
    else do
      outcome <- try (TIO.readFile path)
      pure $ case outcome of
        Left (err :: SomeException) -> Left (failureLine err)
        Right text -> parseGateList text

-- | Each entry with whether its id was already seen earlier in the list.
markRepeats :: [GateEntry] -> [(GateEntry, Bool)]
markRepeats = go []
  where
    go _ [] = []
    go seen (entry : rest) =
      (entry, gateEntryId entry `elem` seen) : go (gateEntryId entry : seen) rest

-- | One gate of the list. An unknown id, an id the list names twice, or a
-- gate that throws gives unknown with the reason; nothing stops the run.
runEntry :: GateEnv -> (GateEntry, Bool) -> IO GateResult
runEntry env (entry, repeated)
  | repeated =
      pure (unknownGate ident title ("The gate list names " <> ident <> " twice; only the first runs."))
  | ident `notElem` knownGateIds =
      pure
        ( unknownGate
            ident
            title
            ("The bot has no gate named \"" <> ident <> "\". It knows " <> T.intercalate ", " knownGateIds <> ".")
        )
  | otherwise = do
      outcome <- try (runGate env entry)
      pure $ case outcome of
        Left (err :: SomeException) ->
          unknownGate ident title (failureLine err <> ".")
        Right result -> result
  where
    ident = gateEntryId entry
    title = fromMaybe (knownGateTitle ident) (gateEntryTitle entry)

-- | Which gate an id names, with its reads and its decision.
runGate :: GateEnv -> GateEntry -> IO GateResult
runGate env entry = case gateEntryId entry of
  "champion-endorsement" -> do
    championGate entry <$> championFacts env
  "open-vote" -> voteGate entry =<< voteFactsOf env
  "unmerged-dependencies" -> depsGate entry =<< depsFactsOf env
  other -> fail ("no gate named " <> T.unpack other)

-- The reads each gate gathers -------------------------------------------

-- | The champion gate's facts: the board, the comments, the report.
championFacts :: GateEnv -> IO ChampionFacts
championFacts env = do
  board <- maybe readNow pure (gateBoard env)
  pure
    ChampionFacts
      { champChampions = gateChampions env
      , champBoard = board
      , champLatestReport = latestReport (gateDelivery env)
      , champComments = commentSigns (gateComments env)
      , champGrantees = Just (gateGrantees env)
      }
  where
    readNow = do
      config <- loadBoardConfig (gateRoot env)
      readForGates (gateGitHub env) config (issueNumber (gateIssue env))

-- | The vote gate's facts: the issue's labels and comments, and the
-- proposal PR's labels.
voteFactsOf :: GateEnv -> IO VoteFacts
voteFactsOf env = do
  proposalLabels <- readProposalLabels (gateGitHub env) (gateIssue env) (specProposal (gateSpec env))
  pure
    VoteFacts
      { voteFactsLabels = issueLabels (gateIssue env)
      , voteFactsComments = Just (gateComments env)
      , voteFactsProposalLabels = proposalLabels
      , voteFactsLatestReport = latestReport (gateDelivery env)
      }

-- | The dependencies gate's facts: everything its checks read.
depsFactsOf :: GateEnv -> IO DepsFacts
depsFactsOf env = do
  settingsMaybe <- compiledDeps env
  case settingsMaybe of
    Nothing ->
      pure
        DepsFacts
          { depsFactIssue = gateIssue env
          , depsFactProposal = specProposal (gateSpec env)
          , depsFactOpenPulls = Left "the gate's settings in the gate list are not valid"
          , depsFactPriors = []
          , depsFactBlockers = Right []
          , depsFactLinked = []
          , depsFactCriteria = specCriteria (gateSpec env)
          , depsFactReports = gateDelivery env
          }
    Just settings -> do
      openPulls <- readOpenPulls (gateGitHub env)
      blockers <- readBlockers (gateGitHub env) (issueNumber (gateIssue env))
      priors <- readPriors (gateGitHub env) (gateIssue env) (priorRefsOf env settings)
      let spec = gateSpec env
          found = findLinkedPrs settings (specProposal spec) (map criterionText (specCriteria spec)) (gateDelivery env)
      linked <- readLinkedPrs (gateGitHub env) (depsMaxPrLinks settings) found
      pure
        DepsFacts
          { depsFactIssue = gateIssue env
          , depsFactProposal = specProposal spec
          , depsFactOpenPulls = openPulls
          , depsFactPriors = priors
          , depsFactBlockers = blockers
          , depsFactLinked = linked
          , depsFactCriteria = specCriteria spec
          , depsFactReports = gateDelivery env
          }

-- | The dependencies gate's settings, from its entry of the gate list.
compiledDeps :: GateEnv -> IO (Maybe DepsSettings)
compiledDeps env = do
  listed <- readGateList (gateRoot env)
  case listed of
    Left _ -> pure Nothing
    Right list -> case filter ((== "unmerged-dependencies") . gateEntryId) (gateListGates list) of
      (entry : _) -> do
        outcome <- compileDepsSettings entry
        pure (either (const Nothing) Just outcome)
      [] -> pure Nothing

-- Small helpers over the environment ------------------------------------

latestReport :: [ReportComment] -> Maybe UTCTime
latestReport [] = Nothing
latestReport reports = Just (maximum (map reportTime reports))

-- | The prior milestones the proposal's section and the issue body name.
priorRefsOf :: GateEnv -> DepsSettings -> [PriorRef]
priorRefsOf env settings =
  findPriorRefs settings (gateIssue env) (texts ++ [issueText])
  where
    sectionTexts =
      [ text
      | Just proposal <- [specProposal (gateSpec env)]
      , Just text <- [sectionTextOf proposal]
      ]
    texts = map ("proposal",) sectionTexts
    issueText = ("issue", issueBody (gateIssue env))
