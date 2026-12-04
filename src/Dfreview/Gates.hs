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
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time.Clock (UTCTime)
import Dfreview.Config (Root, rootFile)
import Dfreview.Gates.Champion (ChampionFacts (..), championGate, gather)
import Dfreview.Gates.Config (GateEntry (..), GateList (..), knownGateIds, knownGateTitle, parseGateList)
import Dfreview.Gates.Deps (depsGate)
import Dfreview.Gates.Deps.Find (findLinkedPrs, findPriorRefs)
import Dfreview.Gates.Deps.Settings (compileDepsSettings)
import Dfreview.Gates.Deps.Types (DepsFacts (..), DepsSettings, LinkedPr (..), PriorIssue (..), PriorRef (..))
import Dfreview.Gates.Facts (readBlockers, readIssueFor, readLinkedPr, readOpenPulls, sectionTextOf)
import Dfreview.Gates.Vote (voteGate)
import Dfreview.Gates.Vote.Types (VoteFacts (..))
import Dfreview.GitHub (Comment, GitHub, Issue (..), Pull (..), getPull)
import Dfreview.Types.Gate (GateResult (..), unknownGate)
import Dfreview.Types.Milestone (Criterion (..), Proposal (..), ReportComment (..), Spec (..), reportTime)
import Dfreview.Types.People (People)
import System.Directory (doesFileExist)

data GateEnv = GateEnv
  { gateRoot :: Root
  , gateGitHub :: GitHub
  , gateIssue :: Issue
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
        Left (err :: SomeException) -> Left (T.pack (takeWhile (/= '\n') (show err)))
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
          unknownGate ident title (T.pack (takeWhile (/= '\n') (show err)) <> ".")
        Right result -> result
  where
    ident = gateEntryId entry
    title = maybe (knownGateTitle ident) id (gateEntryTitle entry)

-- | Which gate an id names, with its reads and its decision.
runGate :: GateEnv -> GateEntry -> IO GateResult
runGate env entry = case gateEntryId entry of
  "champion-endorsement" -> do
    facts <- championFacts env
    championGate entry facts
  "open-vote" -> voteGate entry =<< voteFactsOf env
  "unmerged-dependencies" -> depsGate entry =<< depsFactsOf env
  other -> fail ("no gate named " <> T.unpack other)

-- The reads each gate gathers -------------------------------------------

-- | The champion gate's facts: the board, the comments, the report.
championFacts :: GateEnv -> IO ChampionFacts
championFacts env =
  gather
    (gateGitHub env)
    (gateRoot env)
    (gateIssue env)
    (gateComments env)
    (gateDelivery env)
    (gateChampions env)
    (Just (gateGrantees env))

-- | The vote gate's facts: the issue's labels and comments, and the
-- proposal PR's labels.
voteFactsOf :: GateEnv -> IO VoteFacts
voteFactsOf env = do
  pr <- case specProposal (gateSpec env) of
    Nothing -> pure Nothing
    Just proposal -> do
      answer <- getPull (gateGitHub env) fundRepoName (proposalPr proposal)
      pure (either (const Nothing) Just answer)
  pure
    VoteFacts
      { voteFactsLabels = issueLabels (gateIssue env)
      , voteFactsComments = Just (gateComments env)
      , voteFactsProposalPr = (\p -> (pullUrl p, pullLabels p)) <$> pr
      , voteFactsLatestReport = latestReport (gateDelivery env)
      , voteFactsChampion = Nothing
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
      priors <- mapM (priorRead env) (priorRefsOf env settings)
      linked <- mapM (linkedRead env) (linkedLinksOf env settings)
      pure
        DepsFacts
          { depsFactIssue = gateIssue env
          , depsFactProposal = specProposal (gateSpec env)
          , depsFactOpenPulls = openPulls
          , depsFactPriors = priors
          , depsFactBlockers = blockers
          , depsFactLinked = linked
          , depsFactCriteria = specCriteria (gateSpec env)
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

fundRepoName :: Text
fundRepoName = "canton-foundation/canton-dev-fund"

latestReport :: [ReportComment] -> Maybe UTCTime
latestReport [] = Nothing
latestReport reports = Just (maximum (map reportTime reports))

-- | The prior milestones the proposal's section and the issue body name.
priorRefsOf :: GateEnv -> DepsSettings -> [PriorRef]
priorRefsOf env settings =
  findPriorRefs settings (texts ++ [issueText])
  where
    sectionTexts =
      [ text
      | Just proposal <- [specProposal (gateSpec env)]
      , Just text <- [sectionTextOf proposal]
      ]
    texts = map ("proposal",) sectionTexts
    issueText = ("issue", issueBody (gateIssue env))

-- | One prior milestone reference, with the issue GitHub names for it.
priorRead :: GateEnv -> PriorRef -> IO (Either Text (PriorRef, [PriorIssue]))
priorRead env ref = case priorIssueNumber ref of
  Just number -> do
    answer <- readIssueFor (gateGitHub env) number
    pure (fmap (\issue -> (ref, [toPriorIssue issue])) answer)
  Nothing -> pure (Right (ref, []))

-- | The issue of a prior milestone, as the check reads it.
toPriorIssue :: Issue -> PriorIssue
toPriorIssue issue =
  PriorIssue
    { priorIssueNum = issueNumber issue
    , priorIssueUrl = issueUrl issue
    , priorIssueState = if issueOpen issue then "open" else "closed"
    , priorIssueLabels = issueLabels issue
    }

-- | The PR addresses in the milestone's criteria and delivery report.
linkedLinksOf :: GateEnv -> DepsSettings -> [(Text, Text, Int, Bool)]
linkedLinksOf env settings = findLinkedPrs settings lines'
  where
    lines' =
      map criterionText (specCriteria (gateSpec env))
        ++ concatMap (T.lines . reportBody) (gateDelivery env)

-- | One linked PR address, with GitHub's answer for it.
linkedRead :: GateEnv -> (Text, Text, Int, Bool) -> IO (Text, Either Text [LinkedPr])
linkedRead env (owner, repo, number, onCriterionLine) = do
  answer <- readLinkedPr (gateGitHub env) owner repo number
  let placed = case answer of
        Left why -> Left why
        Right pr ->
          Right [pr {linkedPrInCriteria = onCriterionLine, linkedPrOnCriterionLine = onCriterionLine}]
  pure
    ( owner <> "/" <> repo <> "#" <> T.pack (show number)
    , placed
    )
