-- | The pure portion of requirements collection: deriving delivery data
-- from the issue and comments that the gates sub-step already read.
module Dfreview.Job.RequirementsCollectionSpec (spec) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Dfreview.Config.Limits (ReadLimits (..))
import Dfreview.GitHub (Comment (..), Issue (..))
import Dfreview.Job.RequirementsCollection (ChecksData (..), GatesData (..), collectForChecks)
import Dfreview.Types.Milestone (ReportComment (..), Spec (..), SpecSource (..))
import Test.Hspec (describe, it, shouldBe, shouldSatisfy)
import Test.Hspec qualified as Hspec

at :: Text -> UTCTime
at = fromMaybe (error "bad time") . iso8601ParseM . T.unpack

issue :: Text -> Issue
issue body =
  Issue
    { issueNumber = 1
    , issueTitle = "Milestone 2"
    , issueBody = body
    , issueOpen = True
    , issueAuthor = "grantee-one"
    , issueLabels = []
    , issueAssignees = []
    , issueIsPull = False
    , issueCreatedAt = at "2026-01-01T00:00:00Z"
    , issueUpdatedAt = at "2026-01-15T00:00:00Z"
    , issueClosedAt = Nothing
    , issueUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/1"
    }

comment :: Int -> Text -> Text -> Text -> Comment
comment ident author created body =
  Comment
    { commentId = ident
    , commentAuthor = author
    , commentBody = body
    , commentCreatedAt = at created
    , commentUpdatedAt = at created
    , commentUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/1#issuecomment-" <> T.pack (show ident)
    , commentNodeId = ""
    }

emptySpec :: Spec
emptySpec =
  Spec
    { specSource = FromProposal
    , specMilestone = Just "2"
    , specCriteria = []
    , specNotJudged = []
    , specProposal = Nothing
    , specChampionLines = []
    , specOrganization = Nothing
    , specNotes = []
    }

gatesData :: Issue -> [Comment] -> GatesData
gatesData iss comments =
  GatesData
    { gdIssue = iss
    , gdBodyEditedAt = Nothing
    , gdAllComments = comments
    , gdFilteredComments = comments
    , gdReviewers = []
    , gdSpec = emptySpec
    , gdNotes = []
    }

limits :: ReadLimits
limits = ReadLimits{readLinksPerReport = 10, readReposPerReport = 5, readBodyBytes = 1_000_000}

-- A comment body that reads as a delivery report (>300 chars, 2+ web links,
-- delivery word, no leading quote) — matches the criteria of looksLikeReport.
sampleReport :: Text
sampleReport =
  T.unlines
    [ "We delivered milestone 2 of the grant. The scanner now covers every node"
    , "of a LocalNet, and the ledger keeps its state across a restart. The code"
    , "is released at https://github.com/acme/sdk/tree/v1.2.0, and the packages"
    , "were published as @acme/ledger@1.2.0 and @acme/scanner@1.2.0 the same day."
    , "The evidence of each acceptance criterion is linked: the run of the suite"
    , "of tests is at https://acme.example/report, and the third-party letters"
    , "of support are linked from https://acme.example/letters."
    ]

spec :: Hspec.Spec
spec =
  describe "collectForChecks" $ do
    it "produces a no-report note when no grantee has posted a delivery report" $ do
      let cd = collectForChecks limits ["grantee-one"] (gatesData (issue "") [])
      cdReports cd `shouldBe` []
      cdNotes cd `shouldBe` ["The issue holds no delivery report."]

    it "falls back to the issue's updatedAt when there is no report" $ do
      let cd = collectForChecks limits ["grantee-one"] (gatesData (issue "") [])
      cdReportAt cd `shouldBe` at "2026-01-15T00:00:00Z"

    it "produces no note when a grantee has posted a delivery report" $ do
      let c = comment 10 "grantee-one" "2026-01-10T00:00:00Z" sampleReport
          cd = collectForChecks limits ["grantee-one"] (gatesData (issue "") [c])
      length (cdReports cd) `shouldBe` 1
      cdNotes cd `shouldBe` []

    it "uses the report's creation time as the report-at timestamp" $ do
      let c = comment 10 "grantee-one" "2026-01-10T00:00:00Z" sampleReport
          cd = collectForChecks limits ["grantee-one"] (gatesData (issue "") [c])
      cdReportAt cd `shouldBe` at "2026-01-10T00:00:00Z"

    it "holds a report in the issue's body to the body's last edit, not to the issue's last change" $ do
      let reportAt edited = cdReportAt (collectForChecks limits ["grantee-one"] (gatesData (issue sampleReport) []){gdBodyEditedAt = edited})
      reportAt (Just (at "2026-01-03T00:00:00Z")) `shouldBe` at "2026-01-03T00:00:00Z"
      reportAt Nothing `shouldBe` at "2026-01-01T00:00:00Z"

    it "does not pick a report from a non-grantee commenter" $ do
      let c = comment 10 "reviewer-one" "2026-01-10T00:00:00Z" sampleReport
          cd = collectForChecks limits ["grantee-one"] (gatesData (issue "") [c])
      cdReports cd `shouldBe` []

    it "reads the grantee's short comments with a link when nobody posted a report, and tells of a report by an account outside the grant instead" $ do
      let short = comment 10 "grantee-one" "2026-01-10T00:00:00Z" "PRs: https://github.com/acme/sdk/pull/7"
          outside = comment 11 "stranger" "2026-01-11T00:00:00Z" sampleReport
          collected comments = collectForChecks limits ["grantee-one"] (gatesData (issue "") comments)
          alone = collected [short]
          besides = collected [short, outside]
      (map reportId (cdReports alone), cdUnlinked alone, cdNotes alone) `shouldBe` ([10], [], ["The issue holds no delivery report."])
      (cdReports besides, cdUnlinked besides) `shouldBe` ([], ["stranger"])

    it "names the accounts that posted a comment with a link only when it reads no delivery, also a listed reviewer, and no grantee" $ do
      let short ident author = comment ident author "2026-01-10T00:00:00Z" "PRs: https://github.com/acme/sdk/pull/7"
          outside = comment 13 "stranger" "2026-01-11T00:00:00Z" sampleReport
          commenters comments = cdUnlinkedCommenters (collectForChecks limits ["grantee-one"] (gatesData (issue "") comments){gdReviewers = ["reviewer-one"]})
      commenters [short 10 "reviewer-one", short 11 "stranger"] `shouldBe` ["stranger", "reviewer-one"]
      commenters [short 11 "stranger", short 12 "grantee-one"] `shouldBe` []
      commenters [short 12 "grantee-one", outside] `shouldBe` ["stranger"]

    it "gives the grantee's comments without a link only when it reads no delivery, also none in place of a report" $ do
      let short = comment 10 "grantee-one" "2026-01-10T00:00:00Z" "PRs: https://github.com/acme/sdk/pull/7"
          done = comment 11 "grantee-one" "2026-01-11T00:00:00Z" "The scanner is on main."
          bare comments = cdBareComments (collectForChecks limits ["grantee-one"] (gatesData (issue "") comments))
      map bare [[done], [short, done]] `shouldBe` [[commentUrl done], []]

    it "gives the gates a delivery report, and none when short comments are read in its place" $ do
      let collected body = collectForChecks limits ["grantee-one"] (gatesData (issue "") [comment 10 "grantee-one" "2026-01-10T00:00:00Z" body])
          forGates = map reportId . cdGateReports . collected
      forGates sampleReport `shouldBe` [10]
      forGates "PRs: https://github.com/acme/sdk/pull/7" `shouldBe` []

    it "takes a repository the report links by its page alone as delivered when the issue's title names it" $ do
      let c = comment 10 "grantee-one" "2026-01-10T00:00:00Z" (T.replace "acme/sdk/tree/v1.2.0" "acme-labs/acme-devkit" sampleReport)
          delivered title = cdRepos (collectForChecks limits ["grantee-one"] (gatesData (issue ""){issueTitle = title} [c]))
      delivered "Acme DevKit #18 Milestone 2" `shouldBe` ["acme-labs/acme-devkit"]
      delivered "Milestone 2" `shouldBe` []

    it "gives the delivered repositories past the limit apart from those that the review reads" $ do
      let released = T.unlines ["https://github.com/acme/" <> name <> "/tree/v1.2.0" | name <- ["cli", "web", "app", "docs", "node"]]
          c = comment 10 "grantee-one" "2026-01-10T00:00:00Z" (sampleReport <> released)
          cd = collectForChecks limits ["grantee-one"] (gatesData (issue "") [c])
      cdRepos cd `shouldBe` ["acme/sdk", "acme/cli", "acme/web", "acme/app", "acme/docs"]
      cdReposPastLimit cd `shouldBe` ["acme/node"]

    it "puts a grantee comment posted after the report into laterComments" $ do
      let report' = comment 10 "grantee-one" "2026-01-10T00:00:00Z" sampleReport
          followUp = comment 11 "grantee-one" "2026-01-11T00:00:00Z" "Here is an update."
          cd = collectForChecks limits ["grantee-one"] (gatesData (issue "") [report', followUp])
      map reportId (cdLaterComments cd) `shouldBe` [11]

    it "puts a grantee comment posted before the report into earlierComments, unless a listed reviewer wrote it" $ do
      let submission = comment 8 "grantee-one" "2026-01-08T00:00:00Z" "The adoption report is at https://acme.example/adoption."
          question = comment 9 "reviewer-one" "2026-01-09T00:00:00Z" "Which teams use the SDK?"
          report' = comment 10 "grantee-one" "2026-01-10T00:00:00Z" sampleReport
          cd = collectForChecks limits ["grantee-one", "reviewer-one"] (gatesData (issue "") [submission, question, report']){gdReviewers = ["reviewer-one"]}
      map reportId (cdEarlierComments cd) `shouldBe` [8]

    it "keeps the comments other accounts posted before the report, of those the cutoff kept" $ do
      let confirmation = comment 8 "acme-pay" "2026-01-08T00:00:00Z" "We run the SDK in our wallet."
          dropped = comment 9 "beta-wallet" "2026-01-09T00:00:00Z" "We use the SDK in production."
          report' = comment 10 "grantee-one" "2026-01-10T00:00:00Z" sampleReport
          cd = collectForChecks limits ["grantee-one"] (gatesData (issue "") [confirmation, report']){gdAllComments = [confirmation, dropped, report']}
      map reportId (cdOthers cd) `shouldBe` [8]

    it "keeps no comment of the champion or a listed reviewer that the report does not link" $ do
      let question = comment 8 "Reviewer-One" "2026-01-08T00:00:00Z" "Which teams use the SDK?"
          report' = comment 10 "grantee-one" "2026-01-10T00:00:00Z" sampleReport
          cd = collectForChecks limits ["grantee-one"] (gatesData (issue "") [question, report']){gdReviewers = ["reviewer-one"]}
      cdOthers cd `shouldBe` []

    it "includes the report body in the concatenated report text" $ do
      let c = comment 10 "grantee-one" "2026-01-10T00:00:00Z" sampleReport
          cd = collectForChecks limits ["grantee-one"] (gatesData (issue "") [c])
      cdReportText cd `shouldSatisfy` T.isInfixOf "delivered milestone 2"

    it "leaves a line the report quotes from someone else out of the report text" $ do
      let c = comment 10 "grantee-one" "2026-01-10T00:00:00Z" (sampleReport <> "\n> Please tag the release v1.0.0.\n")
          cd = collectForChecks limits ["grantee-one"] (gatesData (issue "") [c])
      cdReportText cd `shouldSatisfy` T.isInfixOf "delivered milestone 2"
      cdReportText cd `shouldSatisfy` (not . T.isInfixOf "v1.0.0")
