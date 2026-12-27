-- | What a review asks the test host to run, and how it records what it
-- leaves out.
module Dfreview.Job.SandboxSpec (spec) where

import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Checks.TestInput (sdk)
import Dfreview.Job.Sandbox (planOf, targetRecord)
import Dfreview.Post.RenderSpec (checks, start)
import Dfreview.Types.Artifacts (StaticAnalysisArtifact (..))
import Dfreview.Types.Claim (Ecosystem (..), PackageVersion (..))
import Dfreview.Types.Milestone (Context (..), IssueState (..), ReportComment (..))
import Dfreview.Types.Sandbox (Plan (..), RunRecord (..), ownIdOf, subjectOf)
import Test.Hspec

spec :: Spec
spec = do
  describe "planOf" $
    it "asks for an install of each package version that the delivery report names, and not of one that only a later comment names" $
      planPackages (planOf start (reporting "Delivered as `@acme/tool@1.2.3`." "Now at `@acme/tool@2.0.0`.") []) `shouldBe` [PackageVersion Npm "@acme/tool" "1.2.3"]

  describe "targetRecord" $
    it "says why nothing was run, under an id other than that of the first run of the root, which has the same subject" $ do
      let record = targetRecord sdk "no project"
      (recordRepo record, recordDetail record) `shouldBe` (subjectOf sdk, "not run: no project")
      recordId record `shouldNotBe` ownIdOf "repo" (subjectOf sdk)

-- | The checks of a milestone with a delivery report and one later comment.
reporting :: Text -> Text -> StaticAnalysisArtifact
reporting report later = (checks Open){checksContext = (checksContext (checks Open)){contextDelivery = [comment 1 report], contextLater = [comment 2 later]}}
  where
    comment ident body = ReportComment{reportId = ident, reportAuthor = "grantee-one", reportCreatedAt = UTCTime (fromGregorian 2026 1 1) 0, reportEditedAt = Nothing, reportUrl = "", reportBody = body}
