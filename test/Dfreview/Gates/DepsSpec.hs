-- | Tests of the dependencies gate's checks and how they combine.
module Dfreview.Gates.DepsSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime)
import Data.Time.Format (defaultTimeLocale, parseTimeOrError)
import Dfreview.Gates.Deps
  ( checkBlockedBy
  , checkLinkedPrs
  , checkOpenAmendments
  , checkPriorMilestones
  , checkProposalPr
  , decide
  , runChecks
  )
import Dfreview.Gates.Deps.Find qualified as Find
import Dfreview.Gates.Deps.Settings (defaultCriterion, defaultIgnore, defaultPrLink, defaultPriors)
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
import Dfreview.Gates.Facts (readLinkedPrs)
import Dfreview.GitHub (Issue (..), PullState (..))
import Dfreview.Regex (Regex, compileRegex)
import Dfreview.StandIn (Answers, Call (..), asking, issueAddress, proposalPull)
import Dfreview.Types.Gate (GateLink (..), GateResult (..), Level (..))
import Dfreview.Types.Milestone (Proposal (..), ReportComment (..))
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldReturn)

spec :: Spec
spec = do
  settings <- runIO settingsForSpec
  describe "checkProposalPr" $ do
    it "passes when the proposal PR is merged" $ do
      checkLevel (checkProposalPr (Just mergedProposal)) `shouldBe` GatePass
    it "flags a proposal PR that is not merged, and does not say whether it is open" $ do
      let outcome = checkProposalPr (Just openProposal)
      checkLevel outcome `shouldBe` GateFlag
      checkSentences outcome `shouldBe` ["Proposal PR #12 is not merged."]
    it "is unknown when the proposal is not known, and does not say that the issue names none" $ do
      let outcome = checkProposalPr Nothing
      checkLevel outcome `shouldBe` GateUnknown
      checkSentences outcome `shouldBe` ["The proposal is not known, so the bot could not check that its PR is merged."]

  describe "checkOpenAmendments" $ do
    it "flags an open PR that changes the proposal's file" $ do
      let outcome = checkOpenAmendments (Just mergedProposal) (Right [amendment, unrelated])
      checkLevel outcome `shouldBe` GateFlag
      checkSentences outcome `shouldBe` ["1 open PR may change the proposal's file: #9, Amend the grant."]
    it "passes when no open PR changes the proposal's file" $ do
      checkLevel (checkOpenAmendments (Just mergedProposal) (Right [unrelated])) `shouldBe` GatePass
    it "is unknown when the open PRs could not be read" $ do
      checkLevel (checkOpenAmendments (Just mergedProposal) (Left "GitHub answered 500")) `shouldBe` GateUnknown
    it "is unknown when the full list of files of an open PR was not read, and names and links each such PR" $ do
      let one = checkOpenAmendments (Just mergedProposal) (Right [unrelated, unreadPull])
          two = checkOpenAmendments (Just mergedProposal) (Right [unreadPull, unreadPull{openPullNumber = 11, openPullTitle = "Move the proposals"}])
      map checkLevel [one, two] `shouldBe` [GateUnknown, GateUnknown]
      concatMap checkSentences [one, two]
        `shouldBe` [ "The bot could not read the full list of changed files of 1 open PR (#10, Fix the header), so it cannot tell whether the proposal's file is among them."
                   , "The bot could not read the full list of changed files of 2 open PRs (#10, Fix the header and #11, Move the proposals), so it cannot tell whether the proposal's file is among them."
                   ]
      concatMap (map gateLinkUrl . checkLinks) [one, two] `shouldBe` replicate 3 (openPullUrl unreadPull)
    it "flags an open PR when the part of its list that was read has the proposal's file, and says which other PR was not read" $ do
      let outcome = checkOpenAmendments (Just mergedProposal) (Right [unreadPull, amendment{openPullAllRead = False}])
      checkLevel outcome `shouldBe` GateFlag
      checkSentences outcome
        `shouldBe` [ "1 open PR may change the proposal's file: #9, Amend the grant."
                   , "The bot could not read the full list of changed files of 1 open PR (#10, Fix the header), so it cannot tell whether the proposal's file is among them."
                   ]
      map gateLinkUrl (checkLinks outcome) `shouldBe` [openPullUrl amendment, openPullUrl unreadPull]

  describe "checkPriorMilestones" $ do
    it "passes when the milestone names no prior milestone" $ do
      checkLevel (checkPriorMilestones settings []) `shouldBe` GatePass
    it "accepts a prior milestone whose issue carries an accepted label or is closed, and names and links each" $ do
      let labelled = Prior (issueRef "#5") (Right [openIssue{issueLabels = ["GitVote/Passed"]}])
          outcome = checkPriorMilestones settings [labelled, Prior (issueRef "Milestone 1") (Right [closedIssue])]
      checkLevel outcome `shouldBe` GatePass
      checkSentences outcome `shouldBe` ["The prior milestones this one names show signs of acceptance: #5 and Milestone 1."]
      map gateLinkUrl (checkLinks outcome) `shouldBe` [issueUrl openIssue, issueUrl closedIssue]
    it "flags a prior milestone when one of its issues is open with no accepted label, though another is closed" $ do
      let outcome = checkPriorMilestones settings [Prior (issueRef "Milestone 1") (Right [closedIssue, openIssue])]
      checkLevel outcome `shouldBe` GateFlag
      checkSentences outcome `shouldBe` ["This milestone depends on Milestone 1, and not every issue of it shows a sign of acceptance."]
      map gateLinkUrl (checkLinks outcome) `shouldBe` [issueUrl openIssue]
    it "is unknown when no issue was found or it could not be looked up, and says so" $ do
      let outcome = checkPriorMilestones settings [Prior (issueRef "Milestone 1") (Right []), unreadPrior]
      checkLevel outcome `shouldBe` GateUnknown
      checkSentences outcome
        `shouldBe` [ "This milestone depends on Milestone 1, and the bot found no issue for it."
                   , "This milestone depends on #5, which could not be looked up: GitHub answered 500."
                   ]
    it "flags when one prior milestone is not accepted and another one could not be looked up, and says both" $ do
      let outcome = checkPriorMilestones settings [unreadPrior, Prior (issueRef "Milestone 1") (Right [openIssue])]
      checkLevel outcome `shouldBe` GateFlag
      checkSentences outcome
        `shouldBe` [ "This milestone depends on #5, which could not be looked up: GitHub answered 500."
                   , "This milestone depends on Milestone 1, which shows no sign of acceptance."
                   ]

  describe "checkBlockedBy" $ do
    it "passes with no blockers" $ do
      checkLevel (checkBlockedBy (Right [])) `shouldBe` GatePass
    it "flags an open blocker" $ do
      checkLevel (checkBlockedBy (Right [openBlocker])) `shouldBe` GateFlag
    it "is unknown when the blockers could not be read" $ do
      checkLevel (checkBlockedBy (Left "GitHub answered 500")) `shouldBe` GateUnknown

  describe "checkLinkedPrs" $ do
    it "flags an unmerged PR the criteria link" $ do
      checkLevel (checkLinkedPrs [] (Just mergedProposal) [openLinked]) `shouldBe` GateFlag
    it "passes when every linked dependency is merged, and names it" $ do
      let outcome = checkLinkedPrs [] (Just mergedProposal) [mergedLinked]
      checkLevel outcome `shouldBe` GatePass
      checkSentences outcome `shouldBe` ["Every PR this milestone depends on is merged: other/repo#3."]
    it "links in a pass each PR it read, one that the report calls closed too" $ do
      let closed = (linked (Just PullClosed)){linkedPrNumber = 4, linkedPrUrl = pull 4, linkedPrCalledClosed = True}
      map gateLinkUrl (checkLinks (checkLinkedPrs [report] (Just mergedProposal) [mergedLinked, closed]))
        `shouldBe` [pull 3, pull 4]
    it "is unknown when a dependency could not be read" $ do
      checkLevel (checkLinkedPrs [] (Just mergedProposal) [unreadLinked]) `shouldBe` GateUnknown
    it "counts a PR on any line when there is no proposal or its section was not read, and says that no line links one when there is none" $
      forM_ [Nothing, Just mergedProposal{proposalSection = Nothing}] $ \proposal -> do
        linkedGate settings proposal [] ["The plan is in " <> pull 4 <> "."]
          `shouldReturn` (GateFlag, "A PR this milestone depends on is not merged: other/repo#4.")
        linkedGate settings proposal [] ["The plan is ready."]
          `shouldReturn` (GatePass, "No line of the criteria or the delivery report links a PR this milestone depends on.")
    it "passes a PR that is linked on no line about merging, and says which lines it went by" $ do
      gateOnLinked settings [] ["The plan is in " <> pull 4 <> "."]
        `shouldReturn` (GatePass, "No line about merging in the criteria or the delivery report links a PR this milestone depends on.")
    it "says that it looked only at the criteria when no report was read" $ do
      checkSentences (checkLinkedPrs [] (Just mergedProposal) [])
        `shouldBe` ["No line about merging in the criteria links a PR this milestone depends on, and no delivery report was read."]
    it "names a PR once that a criterion and a line of the report link" $ do
      gateOnLinked settings [pull 4 <> " is merged upstream"] ["Merged upstream: " <> pull 4 <> "."]
        `shouldReturn` (GateFlag, "A PR this milestone depends on is not merged: other/repo#4.")
    it "flags the second of two PRs that one line about merging links, when only that one is not merged" $ do
      gateOnLinked settings [] ["Merged upstream: " <> pull 5 <> " and " <> pull 4 <> "."]
        `shouldReturn` (GateFlag, "A PR this milestone depends on is not merged: other/repo#4.")
    it "flags a PR that is not merged, also when another one could not be read" $ do
      gateOnLinked settings [] ["Merged upstream: " <> pull 6 <> " and " <> pull 4 <> "."]
        `shouldReturn` (GateFlag, "A PR this milestone depends on is not merged: other/repo#4.")
    it "passes a line that calls one PR closed and names the merged one, and flags the closed one when only the next line has that word" $ do
      let asked = "On " <> pull 3 <> " we were asked for another source. "
      gateOnLinked settings [] [asked <> "That PR was closed. " <> pull 5 <> " was merged."]
        `shouldReturn` (GatePass, "Every PR this milestone depends on is merged: other/repo#5. A PR that the delivery report calls closed was not counted: other/repo#3.")
      gateOnLinked settings [] [asked <> pull 5 <> " was merged.", "The first PR was closed."]
        `shouldReturn` (GateFlag, "A PR this milestone depends on is not merged: other/repo#3.")
    it "still counts an open PR, and one it could not read, on a line that calls another one closed" $ do
      let line other = pull 3 <> " was closed, and " <> pull other <> " waits to be merged."
      gateOnLinked settings [] [line 4]
        `shouldReturn` (GateFlag, "A PR this milestone depends on is not merged: other/repo#4.")
      gateOnLinked settings [] [line 6]
        `shouldReturn` (GateUnknown, "A PR this milestone depends on was not read: other/repo#6.")
    it "is unknown when the lines link more PRs than the gate may read" $ do
      gateOnLinked settings{depsMaxPrLinks = 1} [] ["Merged upstream: " <> pull 5 <> " and " <> pull 4 <> "."]
        `shouldReturn` (GateUnknown, "A PR this milestone depends on was not read: other/repo#4.")
    it "leaves out a closed PR that its own line calls closed, and says so, also when no section was read" $ do
      let notCounted = " A PR that the delivery report calls closed was not counted: other/repo#3."
      gateOnLinked settings [] [pull 3 <> " was closed unmerged."]
        `shouldReturn` (GatePass, "No line about merging in the criteria or the delivery report links a PR this milestone depends on." <> notCounted)
      linkedGate settings Nothing [] [pull 3 <> " was closed."]
        `shouldReturn` (GatePass, "No line of the criteria or the delivery report links a PR this milestone depends on." <> notCounted)
    it "still flags a closed PR that a criterion links when the report calls it closed" $ do
      gateOnLinked settings [pull 3 <> " is merged upstream"] [pull 3 <> " was closed unmerged."]
        `shouldReturn` (GateFlag, "A PR this milestone depends on is not merged: other/repo#3.")
    it "still flags a closed PR that one line of the report calls closed and another one calls merged" $ do
      gateOnLinked settings [] [pull 3 <> " was closed unmerged.", "Merged upstream: " <> pull 3 <> "."]
        `shouldReturn` (GateFlag, "A PR this milestone depends on is not merged: other/repo#3.")
    it "still flags a closed PR that a criterion links, also when the criterion says rejected" $ do
      gateOnLinked settings [pull 3 <> " is merged upstream, or rejected with a reason"] []
        `shouldReturn` (GateFlag, "A PR this milestone depends on is not merged: other/repo#3.")

  describe "findLinkedPrs" $ do
    it "finds a PR once that two lines link, and one whose link shows its own address in another letter case" $ do
      let lines' = ["Upstream: [https://github.com/Other/Repo/pull/3](https://github.com/other/repo/pull/3), www.github.com/other/repo/pull/4", "Merged: " <> pull 4]
          found = Find.findLinkedPrs settings (Just mergedProposal) [] [report{reportBody = T.unlines lines'}]
       in map linkedPrUrl found `shouldBe` ["https://github.com/Other/Repo/pull/3", "https://github.com/other/repo/pull/4"]

  describe "sectionRead" $
    it "holds only for a proposal whose section on the milestone was read, not for one without it nor where there is no proposal" $
      map Find.sectionRead [Just mergedProposal, Just mergedProposal{proposalSection = Nothing}, Nothing]
        `shouldBe` [True, False, False]

  describe "findPriorRefs" $ do
    it "finds an issue reference and a milestone number, skipping payment lines" $ do
      let text =
            T.unlines
              [ "Prior milestone: #5 must be accepted."
              , "We are paid for milestone 1." -- skipped: a payment line
              , "After successful acceptance of M1, this milestone starts."
              ]
          refs = Find.findPriorRefs settings milestoneIssue [("issue", text)]
       in map priorKey refs `shouldBe` ["#5", "Milestone 1"]
    it "finds each of two milestones that one line names, and a milestone once that two lines name" $ do
      let lines' = ["Starts after delivery of Milestone 1 and after acceptance of M2.", "Due a month after delivery of milestone 01."]
          refs = Find.findPriorRefs settings milestoneIssue{issueTitle = "Milestone 3"} [("proposal", T.unlines lines')]
       in map priorKey refs `shouldBe` ["Milestone 1", "Milestone 2"]
    it "leaves out the issue itself, its own milestones and later ones" $ do
      let numbered = ["Support starts after delivery of Milestone " <> number <> "." | number <- ["1", "2", "3", "4"]]
          refs = Find.findPriorRefs settings milestoneIssue{issueTitle = "Milestones 2-3"} [("issue", T.unlines ("Prior milestone: #1" : numbered))]
       in map priorKey refs `shouldBe` ["Milestone 1"]
    it "keeps every milestone that a text names when the issue's title names none" $ do
      let refs = Find.findPriorRefs settings milestoneIssue{issueTitle = "Some grant"} [("issue", "Starts after delivery of Milestone 2.")]
       in map priorKey refs `shouldBe` ["Milestone 2"]

  describe "runChecks" $ do
    it "runs the listed checks in order and combines their levels" $ do
      let outcomes = runChecks settings factsWithFlag
       in map checkLevel outcomes `shouldBe` [GatePass, GateFlag, GatePass, GatePass, GatePass]
    it "combines to flag when any check flags" $ do
      combinedLevel settings factsWithFlag `shouldBe` GateFlag
    it "combines to unknown when a check is unknown and none flags" $ do
      combinedLevel settings factsWithUnknown `shouldBe` GateUnknown
    it "combines to pass when every check passes" $ do
      combinedLevel settings factsAllPass `shouldBe` GatePass

-- The facts the checks read ---------------------------------------------

factsWithFlag, factsWithUnknown, factsAllPass :: DepsFacts
factsWithFlag = baseFacts{depsFactOpenPulls = Right [amendment]}
factsWithUnknown = baseFacts{depsFactPriors = [unreadPrior]}
factsAllPass = baseFacts

baseFacts :: DepsFacts
baseFacts =
  DepsFacts
    { depsFactIssue = milestoneIssue
    , depsFactProposal = Just mergedProposal
    , depsFactOpenPulls = Right []
    , depsFactPriors = [Prior (issueRef "#5") (Right [closedIssue])]
    , depsFactBlockers = Right []
    , depsFactLinked = [mergedLinked]
    , depsFactCriteria = []
    , depsFactReports = []
    }

milestoneIssue :: Issue
milestoneIssue =
  Issue
    { issueNumber = 1
    , issueTitle = "Milestone 2"
    , issueBody = ""
    , issueOpen = True
    , issueAuthor = "someone"
    , issueLabels = []
    , issueAssignees = []
    , issueIsPull = False
    , issueCreatedAt = at "2026-10-01T10:00:00Z"
    , issueUpdatedAt = at "2026-10-01T10:00:00Z"
    , issueClosedAt = Nothing
    , issueUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/1"
    }

mergedProposal, openProposal :: Proposal
mergedProposal =
  Proposal
    { proposalPr = 12
    , proposalPath = "proposals/grant.md"
    , proposalCommit = "abc123"
    , proposalText = ""
    , proposalAuthor = "someone"
    , proposalMergedAt = Just (at "2026-10-01T10:00:00Z")
    , proposalSection = Just (1, 2)
    , proposalParts = []
    , proposalOutside = Nothing
    , proposalGrant = []
    }
openProposal = mergedProposal{proposalMergedAt = Nothing}

amendment, unrelated, unreadPull :: OpenPull
amendment =
  OpenPull
    { openPullNumber = 9
    , openPullTitle = "Amend the grant"
    , openPullUrl = "https://github.com/canton-foundation/canton-dev-fund/pull/9"
    , openPullFiles = ["proposals/grant.md"]
    , openPullAllRead = True
    }
unrelated =
  amendment
    { openPullNumber = 10
    , openPullTitle = "Fix the header"
    , openPullUrl = "https://github.com/canton-foundation/canton-dev-fund/pull/10"
    , openPullFiles = ["README.md"]
    }
unreadPull = unrelated{openPullAllRead = False}

issueRef :: Text -> PriorRef
issueRef key =
  PriorRef
    { priorKey = key
    , priorQuote = "Prior milestone: " <> key
    , priorSource = "issue"
    , priorIssueNumber = Just 5
    , priorMilestone = Nothing
    }

unreadPrior :: Prior
unreadPrior = Prior (issueRef "#5") (Left "GitHub answered 500")

openIssue, closedIssue :: Issue
openIssue = milestoneIssue{issueNumber = 5, issueUrl = issueAddress 5}
closedIssue = openIssue{issueNumber = 6, issueOpen = False, issueUrl = issueAddress 6}

openBlocker :: Blocker
openBlocker =
  Blocker
    { blockerRepo = "other/repo"
    , blockerNumber = 8
    , blockerUrl = "https://github.com/other/repo/issues/8"
    , blockerState = "open"
    , blockerTitle = "The blocker"
    }

openLinked, mergedLinked, unreadLinked :: LinkedPr
openLinked = linked (Just PullOpen)
mergedLinked = linked (Just PullMerged)
unreadLinked = linked Nothing

linked :: Maybe PullState -> LinkedPr
linked state =
  LinkedPr
    { linkedPrRepo = "other/repo"
    , linkedPrNumber = 3
    , linkedPrUrl = "https://github.com/other/repo/pull/3"
    , linkedPrState = state
    , linkedPrCalledClosed = False
    }

-- What the gate says when it runs the linked-prs check alone, on the PRs that
-- these criteria and these lines of the report link, as GitHub answers them.
gateOnLinked :: DepsSettings -> [Text] -> [Text] -> IO (Level, Text)
gateOnLinked settings = linkedGate settings (Just mergedProposal)

-- The same with this proposal, or with none.
linkedGate :: DepsSettings -> Maybe Proposal -> [Text] -> [Text] -> IO (Level, Text)
linkedGate settings proposal criteria lines' = do
  (prs, _) <- asking otherRepo $ \gh ->
    readLinkedPrs gh (depsMaxPrLinks settings) (Find.findLinkedPrs settings proposal criteria reports)
  let gate = decide settings{depsChecks = ["linked-prs"]} baseFacts{depsFactProposal = proposal, depsFactLinked = prs, depsFactReports = reports}
  pure (gateLevel gate, gateSummary gate)
  where
    reports = [report{reportBody = T.unlines lines'}]

-- The address of a PR of other/repo.
pull :: Int -> Text
pull number = "https://github.com/other/repo/pull/" <> T.pack (show number)

-- What GitHub answers for the PRs of other/repo: 3 is closed, 4 is open, 5
-- is merged, and the repository has no other.
otherRepo :: Answers
otherRepo call = case callPath call of
  "/repos/other/repo/pulls/3" -> (200, answer 3 ["state" .= String "closed"])
  "/repos/other/repo/pulls/4" -> (200, answer 4 [])
  "/repos/other/repo/pulls/5" -> (200, answer 5 ["state" .= String "closed", "merged_at" .= String "2026-09-30T10:00:00Z"])
  _ -> (404, Null)
  where
    answer number given = proposalPull number (("html_url" .= pull number) : given)

report :: ReportComment
report =
  ReportComment
    { reportId = 7
    , reportAuthor = "someone"
    , reportCreatedAt = at "2026-10-01T10:00:00Z"
    , reportEditedAt = Nothing
    , reportUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/1#issuecomment-7"
    , reportBody = "Delivered."
    }

-- The combined level the gate reports, as decide does.
combinedLevel :: DepsSettings -> DepsFacts -> Level
combinedLevel settings facts
  | GateFlag `elem` levels = GateFlag
  | GateUnknown `elem` levels = GateUnknown
  | otherwise = GatePass
  where
    levels = map checkLevel (runChecks settings facts)

-- The settings the checks need, with the gate list's default patterns
-- compiled as the gate compiles them. The patterns are read from the same
-- defaults @config/gates.yml@ writes, so the text the tests use is matched
-- the way the checked-in file matches it.
settingsForSpec :: IO DepsSettings
settingsForSpec = do
  priors <- mapM compileSetting defaultPriors
  ignore <- compileSetting defaultIgnore
  link <- compileSetting defaultPrLink
  criterion <- compileSetting defaultCriterion
  pure
    DepsSettings
      { depsChecks = ["proposal-pr", "open-amendments", "prior-milestones", "blocked-by", "linked-prs"]
      , depsPriorPatterns = priors
      , depsIgnoreLine = ignore
      , depsAcceptedLabels = ["gitvote/passed"]
      , depsPrLink = link
      , depsCriterionLine = criterion
      , depsMaxPrLinks = 30
      }

compileSetting :: Text -> IO Regex
compileSetting source = do
  outcome <- compileRegex source
  either (fail . T.unpack) pure outcome

at :: Text -> UTCTime
at stamp = parseTimeOrError True defaultTimeLocale "%FT%TZ" (T.unpack stamp)
