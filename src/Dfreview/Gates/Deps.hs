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

import Data.Containers.ListUtils (nubOrd)
import Data.List (partition)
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
  , Prior (..)
  , PriorRef (..)
  )
import Dfreview.GitHub (Issue (..), PullState (..))
import Dfreview.Text (day, plural, sentenceList)
import Dfreview.Types.Gate (GateLink (..), GateResult (..), Level (..), unknownGate)
import Dfreview.Types.Milestone (Proposal (..), ReportComment)

-- The checks ---------------------------------------------------------------

-- | The level a prior issue's signs give: an accepted label, or a closed
-- issue, accepts it; an open issue with neither flags.
priorAccepted :: DepsSettings -> Issue -> Bool
priorAccepted settings issue
  | any (\label -> label `elem` map T.toLower (issueLabels issue)) acceptedLower = True
  | otherwise = not (issueOpen issue)
  where
    acceptedLower = map T.toLower (depsAcceptedLabels settings)

-- | A check's outcome, from its level, its sentences and its links.
checkOutcome :: Level -> [Text] -> [GateLink] -> CheckOutcome
checkOutcome level sentences links = CheckOutcome{checkLevel = level, checkSentences = sentences, checkLinks = links}

-- | The level of several outcomes together: a flag when one flags, unknown
-- when one is unknown, else a pass.
levelOf :: [CheckOutcome] -> Level
levelOf outcomes
  | GateFlag `elem` levels = GateFlag
  | GateUnknown `elem` levels = GateUnknown
  | otherwise = GatePass
  where
    levels = map checkLevel outcomes

-- | A check the bot could not decide, with the one sentence that says why.
unknown :: Text -> CheckOutcome
unknown why = checkOutcome GateUnknown [why] []

-- | A link of a gate's line: its address and its words.
gateLink :: Text -> Text -> GateLink
gateLink url label = GateLink{gateLinkUrl = url, gateLinkLabel = label}

-- | The proposal PR: merged passes, and one that is not, open or closed, flags.
checkProposalPr :: Maybe Proposal -> CheckOutcome
checkProposalPr Nothing = unknown "The proposal is not known, so the bot could not check that its PR is merged."
checkProposalPr (Just proposal) =
  CheckOutcome
    { checkLevel = if isMerged then GatePass else GateFlag
    , checkSentences =
        [ if isMerged
            then "Proposal PR #" <> pr <> " was merged" <> mergedOn <> "."
            else "Proposal PR #" <> pr <> " is not merged."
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
-- makes the check unknown, not clean, and so does an open PR whose paths
-- were not all read, when the file is not among those that were.
checkOpenAmendments :: Maybe Proposal -> Either Text [OpenPull] -> CheckOutcome
checkOpenAmendments Nothing _ = unknown "The proposal is not known, so open amendments were not looked for."
checkOpenAmendments _ (Left why) = unknown ("Open amendments were not looked for: " <> why <> ".")
checkOpenAmendments (Just proposal) (Right openPulls) = case (flagged, unread) of
  ([], []) -> checkOutcome GatePass ["No open PR changes the proposal's file."] []
  ([], _) -> checkOutcome GateUnknown [cannotTell] (linksOf unread)
  (_, []) -> checkOutcome GateFlag [mayChange] (linksOf flagged)
  _ -> checkOutcome GateFlag [mayChange, cannotTell] (linksOf (flagged <> unread))
  where
    (flagged, others) = partition (elem (T.pack (proposalPath proposal)) . openPullFiles) openPulls
    unread = filter (not . openPullAllRead) others
    mayChange = plural (length flagged) "open PR" <> " may change the proposal's file: " <> namesOf flagged <> "."
    cannotTell =
      "The bot could not read the full list of changed files of "
        <> plural (length unread) "open PR"
        <> " ("
        <> namesOf unread
        <> "), so it cannot tell whether the proposal's file is among them."
    namesOf prs = sentenceList ["#" <> T.pack (show (openPullNumber p)) <> ", " <> openPullTitle p | p <- prs]
    linksOf prs = [gateLink (openPullUrl p) "open PR" | p <- prs]

-- | Prior milestones: each has an answer of its own ('checkPrior'). When all
-- are accepted, one sentence names them.
checkPriorMilestones :: DepsSettings -> [Prior] -> CheckOutcome
checkPriorMilestones settings priors
  | null priors = checkOutcome GatePass ["This milestone names no prior milestone it depends on."] []
  | null notAccepted = checkOutcome GatePass [accepted] links
  | otherwise = checkOutcome (levelOf outcomes) notAccepted links
  where
    outcomes = map (checkPrior settings) priors
    notAccepted = concatMap checkSentences outcomes
    accepted = "The prior milestones this one names show signs of acceptance: " <> sentenceList (map (priorKey . priorRef) priors) <> "."
    links = concatMap checkLinks outcomes

-- | One prior milestone: accepted, without a sentence, when each of its issues
-- carries an accepted label or is closed. An open one without such a label
-- flags and is linked. A milestone without an issue, or that could not be
-- looked up, leaves the check unknown.
checkPrior :: DepsSettings -> Prior -> CheckOutcome
checkPrior settings prior = case partition (priorAccepted settings) <$> priorIssues prior of
  Left why -> unknown (dependsOnIt <> ", which could not be looked up: " <> why <> ".")
  Right ([], []) -> unknown (dependsOnIt <> ", and the bot found no issue for it.")
  Right (accepted, []) -> checkOutcome GatePass [] (map link accepted)
  Right ([], open) -> flag ", which shows no sign of acceptance." open
  Right (_, open) -> flag ", and not every issue of it shows a sign of acceptance." open
  where
    dependsOnIt = "This milestone depends on " <> priorKey (priorRef prior)
    flag rest open = checkOutcome GateFlag [dependsOnIt <> rest] (map link open)
    link issue = gateLink (issueUrl issue) "prior milestone"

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
runChecks settings facts = map outcome (nubOrd (depsChecks settings))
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

-- | The gate: flags when any check flags, unknown when one is unknown,
-- else passes; the summary joins what the checks say.
decide :: DepsSettings -> DepsFacts -> GateResult
decide settings facts =
  GateResult
    { gateId = "unmerged-dependencies"
    , gateTitle = "Unmerged or unaccepted dependencies"
    , gateLevel = levelOf outcomes
    , gateSummary = T.unwords (concatMap checkSentences outcomes)
    , gateLinks = concatMap checkLinks outcomes
    }
  where
    outcomes = runChecks settings facts

-- | The gate, with the settings read from its entry.
depsGate :: GateEntry -> DepsFacts -> IO GateResult
depsGate entry facts = do
  settings <- compileDepsSettings entry
  pure $ case settings of
    Left why -> unknownGate (gateEntryId entry) (gateEntryTitleOf entry) ("its settings in the gate list are not valid: " <> why)
    Right ok -> decide ok facts
  where
    gateEntryTitleOf e = fromMaybe "Unmerged or unaccepted dependencies" (gateEntryTitle e)
