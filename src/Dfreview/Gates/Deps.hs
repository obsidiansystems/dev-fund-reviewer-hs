-- | Gate 3: the dependencies gate's checks and its decision.
--
-- Every form of dependency seen on milestone issues is one check: the
-- proposal PR is not merged; an open PR changes the proposal's file; a
-- prior milestone shows no sign of acceptance; a GitHub @blocked by@ link
-- points at an open issue; and a PR that the milestone's criteria or the
-- report's merge lines link is not merged, but for a closed one when only the
-- report has such lines and each of them calls it closed. The gate flags when
-- any check flags, is unknown when one could not be read, and otherwise
-- passes; its summary joins what the checks say.
--
-- The decisions are pure: each check takes what was read ('DepsFacts') and
-- answers a level, a sentence and the links it read. The reads themselves
-- are in "Dfreview.Gates.Facts", and the settings in
-- "Dfreview.Gates.Deps.Settings".
module Dfreview.Gates.Deps
  ( checkProposalPr
  , checkOpenAmendments
  , checkPriorMilestones
  , checkBlockedBy
  , checkLinkedPrs
  , runChecks
  , decide
  , depsGate
  ) where

import Data.Either (lefts)
import Data.List (nub, partition)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.Gates.Config (GateEntry (..))
import Dfreview.Gates.Deps.Find (sectionRead)
import Dfreview.Gates.Deps.Settings (compileDepsSettings)
import Dfreview.Gates.Deps.Types
  ( Blocker (..)
  , CheckOutcome (..)
  , DepsFacts (..)
  , DepsSettings (..)
  , LinkedPr (..)
  , OpenPull (..)
  , PriorIssue (..)
  , PriorRef (..)
  )
import Dfreview.GitHub (PullState (..))
import Dfreview.Text (day, plural, sentenceList)
import Dfreview.Types.Gate (GateLink (..), GateResult (..), Level (..), unknownGate)
import Dfreview.Types.Milestone (Proposal (..), ReportComment)

-- The checks ---------------------------------------------------------------

-- | The level a prior issue's signs give: an accepted label, or a closed
-- issue, accepts it; an open issue with neither flags.
priorAccepted :: DepsSettings -> PriorIssue -> Bool
priorAccepted settings issue
  | any (\label -> label `elem` map T.toLower (priorIssueLabels issue)) acceptedLower = True
  | otherwise = priorIssueState issue == "closed"
  where
    acceptedLower = map T.toLower (depsAcceptedLabels settings)

-- | A check's outcome, from its level, its sentences and its links.
checkOutcome :: Level -> [Text] -> [GateLink] -> CheckOutcome
checkOutcome level sentences links = CheckOutcome{checkLevel = level, checkSentences = sentences, checkLinks = links}

-- | A check the bot could not decide, with the one sentence that says why.
unknown :: Text -> CheckOutcome
unknown why = checkOutcome GateUnknown [why] []

-- | A link of a gate's line: its address and its words.
gateLink :: Text -> Text -> GateLink
gateLink url label = GateLink{gateLinkUrl = url, gateLinkLabel = label}

-- | The proposal PR: merged passes, open flags.
checkProposalPr :: Maybe Proposal -> CheckOutcome
checkProposalPr Nothing = unknown "The issue names no proposal PR, so the bot could not check it."
checkProposalPr (Just proposal) =
  CheckOutcome
    { checkLevel = if isMerged then GatePass else GateFlag
    , checkSentences =
        [ if isMerged
            then "Proposal PR #" <> pr <> " was merged" <> mergedOn <> "."
            else "Proposal PR #" <> pr <> " is open and not merged."
        ]
    , checkLinks = [gateLink (pullAddress pr) "proposal PR"]
    }
  where
    pr = T.pack (show (proposalPr proposal))
    isMerged = isJust (proposalMergedAt proposal)
    mergedOn = case proposalMergedAt proposal of
      Just at -> " on " <> day at
      Nothing -> ""

pullAddress :: Text -> Text
pullAddress n = "https://github.com/" <> fundRepo <> "/pull/" <> n

-- | Open amendments: open PRs of the Fund repository that change the
-- proposal's file. Each one is a flag; a list that could not be read
-- makes the check unknown, not clean.
checkOpenAmendments :: Maybe Proposal -> Either Text [OpenPull] -> CheckOutcome
checkOpenAmendments Nothing _ = unknown "The proposal is not known, so open amendments were not looked for."
checkOpenAmendments (Just proposal) pulls = case pulls of
  Left why -> unknown ("Open amendments were not looked for: " <> why <> ".")
  Right openPulls -> case [p | p <- openPulls, T.pack (proposalPath proposal) `elem` openPullFiles p] of
    [] -> checkOutcome GatePass ["No open PR changes the proposal's file."] []
    flagged ->
      checkOutcome
        GateFlag
        [plural (length flagged) "open PR" <> " may change the proposal's file: " <> sentenceList (map describe flagged) <> "."]
        [gateLink (openPullUrl p) "open PR" | p <- flagged]
  where
    describe p = "#" <> T.pack (show (openPullNumber p)) <> ", " <> openPullTitle p

-- | Prior milestones: a named one is accepted when its issue carries an
-- accepted label or is closed; an open one flags, and a read that failed
-- leaves the check unknown.
checkPriorMilestones :: DepsSettings -> [Either Text (PriorRef, [PriorIssue])] -> CheckOutcome
checkPriorMilestones settings priors
  | null priors = checkOutcome GatePass ["This milestone names no prior milestone it depends on."] []
  | otherwise =
      let answered = [(ref, issues) | Right (ref, issues) <- priors]
          unread = lefts priors
          refused = [ref | (ref, issues) <- answered, not (null issues), not (all (priorAccepted settings) issues)]
          level
            | not (null refused) = GateFlag
            | not (null unread) = GateUnknown
            | otherwise = GatePass
          sentences
            | not (null refused) =
                [ "This milestone depends on " <> priorKey ref <> ", which shows no sign of acceptance."
                | ref <- refused
                ]
            | not (null unread) = ["A prior milestone could not be read: " <> sentenceList unread <> "."]
            | otherwise = ["The prior milestones this one names show signs of acceptance."]
          links =
            [gateLink (priorIssueUrl issue) "prior milestone" | (_, issues) <- answered, issue <- issues]
       in checkOutcome level sentences links

-- | GitHub @blocked by@ links: open blockers flag.
checkBlockedBy :: Either Text [Blocker] -> CheckOutcome
checkBlockedBy answer = case answer of
  Left why -> unknown ("The GitHub \"blocked by\" links could not be read: " <> why <> ".")
  Right blockers ->
    let open = [b | b <- blockers, blockerState b == "open"]
        level = if null open then GatePass else GateFlag
        sentences
          | null open = [if null blockers then "No open GitHub \"blocked by\" link." else "Every blocker is closed."]
          | otherwise =
              [ "Blocked by "
                  <> plural (length open) "open issue"
                  <> ": "
                  <> sentenceList [blockerRepo b <> "#" <> T.pack (show (blockerNumber b)) | b <- open]
                  <> "."
              ]
        links = [gateLink (blockerUrl b) "blocking issue" | b <- open]
     in checkOutcome level sentences links

-- | Linked PRs: one that is not merged flags, but for a closed one that the
-- report's own lines call closed, as they say themselves that it did not land.
-- One that was not read leaves the check unknown. A pass names and links each
-- PR it read, with a closed one it did not count in a sentence of its own.
-- With no dependency the sentence says where one was looked for.
checkLinkedPrs :: [ReportComment] -> Maybe Proposal -> [LinkedPr] -> CheckOutcome
checkLinkedPrs reports proposal linked
  | not (null unmerged) =
      checkOutcome
        GateFlag
        ["A PR this milestone depends on is not merged: " <> namesOf unmerged <> "."]
        (linksOf unmerged)
  | not (null unread) = unknown ("A PR this milestone depends on was not read: " <> namesOf unread <> ".")
  | otherwise = checkOutcome GatePass (passed : notCounted) (linksOf linked)
  where
    (closed, dependencies) = partition (\p -> linkedPrState p == Just PullClosed && linkedPrCalledClosed p) linked
    unmerged = [p | p <- dependencies, maybe False (/= PullMerged) (linkedPrState p)]
    unread = [p | p <- dependencies, isNothing (linkedPrState p)]
    namesOf prs = sentenceList [linkedPrRepo p <> "#" <> T.pack (show (linkedPrNumber p)) | p <- prs]
    linksOf prs = [gateLink (linkedPrUrl p) "linked PR" | p <- prs]
    notCounted = ["A PR that the delivery report calls closed was not counted: " <> namesOf closed <> "." | not (null closed)]
    passed
      | not (null dependencies) = "Every PR this milestone depends on is merged: " <> namesOf dependencies <> "."
      | null reports = noLine <> "the criteria links a PR this milestone depends on, and no delivery report was read."
      | otherwise = noLine <> "the criteria or the delivery report links a PR this milestone depends on."
    noLine = if sectionRead proposal then "No line about merging in " else "No line of "

-- The gate ---------------------------------------------------------------

-- | Run the listed checks, in the file's order, once each.
runChecks :: DepsSettings -> DepsFacts -> [CheckOutcome]
runChecks settings facts = map outcome (dedupe (depsChecks settings))
  where
    outcome name = fromMaybe (unknown ("The bot has no check named " <> name <> ".")) (outcomeOf name)
    outcomeOf = \case
      "proposal-pr" -> Just (checkProposalPr (depsFactProposal facts))
      "open-amendments" ->
        Just (checkOpenAmendments (depsFactProposal facts) (depsFactOpenPulls facts))
      "prior-milestones" -> Just (checkPriorMilestones settings (depsFactPriors facts))
      "blocked-by" -> Just (checkBlockedBy (depsFactBlockers facts))
      "linked-prs" ->
        Just (checkLinkedPrs (depsFactReports facts) (depsFactProposal facts) (depsFactLinked facts))
      _ -> Nothing
    dedupe = nub

-- | The gate: flags when any check flags, unknown when one is unknown,
-- else passes; the summary joins what the checks say.
decide :: DepsSettings -> DepsFacts -> GateResult
decide settings facts =
  GateResult
    { gateId = "unmerged-dependencies"
    , gateTitle = "Unmerged or unaccepted dependencies"
    , gateLevel = level
    , gateSummary = T.unwords (concatMap checkSentences outcomes)
    , gateLinks = concatMap checkLinks outcomes
    }
  where
    outcomes = runChecks settings facts
    level
      | GateFlag `elem` map checkLevel outcomes = GateFlag
      | GateUnknown `elem` map checkLevel outcomes = GateUnknown
      | otherwise = GatePass

-- | The gate, with the settings read from its entry.
depsGate :: GateEntry -> DepsFacts -> IO GateResult
depsGate entry facts = do
  settings <- compileDepsSettings entry
  pure $ case settings of
    Left why -> unknownGate (gateEntryId entry) (gateEntryTitleOf entry) ("its settings in the gate list are not valid: " <> why)
    Right ok -> decide ok facts
  where
    gateEntryTitleOf e = fromMaybe "Unmerged or unaccepted dependencies" (gateEntryTitle e)
