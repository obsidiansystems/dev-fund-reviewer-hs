-- | Tests of the dependencies gate's checks and how they combine.
module Dfreview.Gates.DepsSpec (spec) where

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
  , PriorIssue (..)
  , PriorRef (..)
  )
import Dfreview.GitHub (Issue (..))
import Dfreview.Regex (Regex, compileRegex)
import Dfreview.Types.Gate (Level (..))
import Dfreview.Types.Milestone (Proposal (..), ReportComment (..))
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = do
  settings <- runIO settingsForSpec
  describe "checkProposalPr" $ do
    it "passes when the proposal PR is merged" $ do
      checkLevel (checkProposalPr (Just mergedProposal)) `shouldBe` GatePass
    it "flags when the proposal PR is open" $ do
      checkLevel (checkProposalPr (Just openProposal)) `shouldBe` GateFlag
    it "is unknown when the issue names no proposal PR" $ do
      checkLevel (checkProposalPr Nothing) `shouldBe` GateUnknown

  describe "checkOpenAmendments" $ do
    it "flags an open PR that changes the proposal's file" $ do
      let outcome = checkOpenAmendments (Just mergedProposal) (Right [amendment])
       in do
            checkLevel outcome `shouldBe` GateFlag
            "#9" `T.isInfixOf` T.unwords (checkSentences outcome) `shouldBe` True
    it "passes when no open PR changes the proposal's file" $ do
      checkLevel (checkOpenAmendments (Just mergedProposal) (Right [unrelated])) `shouldBe` GatePass
    it "is unknown when the open PRs could not be read" $ do
      checkLevel (checkOpenAmendments (Just mergedProposal) (Left "GitHub answered 500")) `shouldBe` GateUnknown

  describe "checkPriorMilestones" $ do
    it "passes when the milestone names no prior milestone" $ do
      checkLevel (checkPriorMilestones settings []) `shouldBe` GatePass
    it "accepts a prior milestone whose issue carries an accepted label" $ do
      let outcome = checkPriorMilestones settings [Right (issueRef "#5", [acceptedIssue])]
       in checkLevel outcome `shouldBe` GatePass
    it "flags a prior milestone whose issue is open with no accepted label" $ do
      let outcome = checkPriorMilestones settings [Right (issueRef "#5", [openIssue])]
       in do
            checkLevel outcome `shouldBe` GateFlag
            "shows no sign of acceptance" `T.isInfixOf` T.unwords (checkSentences outcome) `shouldBe` True
    it "is unknown when the prior issue could not be read" $ do
      checkLevel (checkPriorMilestones settings [Left "GitHub answered 500"]) `shouldBe` GateUnknown

  describe "checkBlockedBy" $ do
    it "passes with no blockers" $ do
      checkLevel (checkBlockedBy (Right [])) `shouldBe` GatePass
    it "flags an open blocker" $ do
      checkLevel (checkBlockedBy (Right [openBlocker])) `shouldBe` GateFlag
    it "is unknown when the blockers could not be read" $ do
      checkLevel (checkBlockedBy (Left "GitHub answered 500")) `shouldBe` GateUnknown

  describe "checkLinkedPrs" $ do
    it "flags an unmerged PR the criteria link" $ do
      checkLevel (checkLinkedPrs [] True (Right [openLinked True])) `shouldBe` GateFlag
    it "passes when every linked dependency is merged" $ do
      checkLevel (checkLinkedPrs [] True (Right [mergedLinked True])) `shouldBe` GatePass
    it "is unknown when a dependency could not be read" $ do
      checkLevel (checkLinkedPrs [] True (Right [unreadLinked True])) `shouldBe` GateUnknown
    it "counts a PR the report cites as a dependency when no section was read" $ do
      checkLevel (checkLinkedPrs [report] False (Right [openLinked False])) `shouldBe` GateFlag
    it "passes a PR that is linked on no line about merging, and says which lines it went by" $ do
      let outcome = checkLinkedPrs [report] True (Right [openLinked False])
       in do
            checkLevel outcome `shouldBe` GatePass
            checkSentences outcome `shouldBe` ["No line about merging in the criteria or the delivery report links a PR this milestone depends on."]
    it "says that it looked only at the criteria when no report was read" $ do
      checkSentences (checkLinkedPrs [] True (Right []))
        `shouldBe` ["No line about merging in the criteria links a PR this milestone depends on, and no delivery report was read."]

  describe "findPriorRefs" $ do
    it "finds an issue reference and a milestone number, skipping payment lines" $ do
      let text =
            T.unlines
              [ "Prior milestone: #5 must be accepted."
              , "We are paid for milestone 1." -- skipped: a payment line
              , "After successful acceptance of M2, this milestone starts."
              ]
          refs = Find.findPriorRefs settings [("issue", text)]
       in map priorKey refs `shouldBe` ["#5", "Milestone 2"]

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
factsWithUnknown = baseFacts{depsFactPriors = [Left "GitHub answered 500"]}
factsAllPass = baseFacts

baseFacts :: DepsFacts
baseFacts =
  DepsFacts
    { depsFactIssue = milestoneIssue
    , depsFactProposal = Just mergedProposal
    , depsFactOpenPulls = Right []
    , depsFactPriors = [Right (issueRef "#5", [acceptedIssue])]
    , depsFactBlockers = Right []
    , depsFactLinked = [("other/repo#3", Right [mergedLinked True])]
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
    }
openProposal = mergedProposal{proposalMergedAt = Nothing}

amendment, unrelated :: OpenPull
amendment = OpenPull 9 "Amend the grant" "https://github.com/canton-foundation/canton-dev-fund/pull/9" ["proposals/grant.md"]
unrelated = OpenPull 10 "Fix the header" "https://github.com/canton-foundation/canton-dev-fund/pull/10" ["README.md"]

issueRef :: Text -> PriorRef
issueRef key =
  PriorRef
    { priorKey = key
    , priorQuote = "Prior milestone: " <> key
    , priorSource = "issue"
    , priorIssueNumber = Just 5
    , priorMilestone = Nothing
    }

acceptedIssue, openIssue :: PriorIssue
acceptedIssue = PriorIssue 5 "https://github.com/canton-foundation/canton-dev-fund/issues/5" "closed" ["gitvote/passed"]
openIssue = PriorIssue 5 "https://github.com/canton-foundation/canton-dev-fund/issues/5" "open" []

openBlocker :: Blocker
openBlocker =
  Blocker
    { blockerRepo = "other/repo"
    , blockerNumber = 8
    , blockerUrl = "https://github.com/other/repo/issues/8"
    , blockerState = "open"
    , blockerTitle = "The blocker"
    }

openLinked, mergedLinked, unreadLinked :: Bool -> LinkedPr
openLinked onLine = linked "open" (Just False) onLine
mergedLinked onLine = linked "merged" (Just True) onLine
unreadLinked onLine = linked "unread" Nothing onLine

linked :: Text -> Maybe Bool -> Bool -> LinkedPr
linked state merged onLine =
  LinkedPr
    { linkedPrRepo = "other/repo"
    , linkedPrNumber = 3
    , linkedPrUrl = "https://github.com/other/repo/pull/3"
    , linkedPrState = state
    , linkedPrMerged = merged
    , linkedPrInCriteria = onLine
    , linkedPrOnCriterionLine = onLine
    }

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
