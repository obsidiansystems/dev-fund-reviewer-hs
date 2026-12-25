-- | "Dfreview.Types.Milestone": the context, as later jobs read it back
-- from @checks.json@.
module Dfreview.Types.MilestoneSpec (spec) where

import Data.Aeson (Value (..), eitherDecode, encode, toJSON)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Dfreview.Types.Milestone (Context (..), IssueRef (..), IssueState (..), OtherComment (..), ReportComment (..), SpecSource (..))
import Dfreview.Types.Milestone qualified as M
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Types.Milestone" $ do
  it "reads back a context as a job writes it" $
    eitherDecode (encode aContext) `shouldBe` Right aContext

  it "reads a context an older build wrote, with no others, as one with none" $
    case toJSON aContext of
      Object written -> eitherDecode (encode (Object (KeyMap.delete "others" written))) `shouldBe` Right aContext{contextOthers = []}
      _ -> expectationFailure "a context is not written as an object"

  it "reads a criterion an older build wrote, with no raw, as one with none" $
    eitherDecode "{\"id\": \"A1\", \"kind\": \"acceptance\", \"line\": 1, \"text\": \"The tool runs.\"}"
      `shouldBe` Right M.Criterion{M.criterionId = "A1", M.criterionKind = M.Acceptance, M.criterionText = "The tool runs.", M.criterionRaw = Nothing, M.criterionLine = 1}

-- | A context with a report, a later comment and one comment by another
-- account, and no criteria or targets.
aContext :: Context
aContext =
  Context
    { contextIssue = IssueRef{issueRefNumber = 1, issueRefTitle = "Milestone 1", issueRefUrl = "", issueRefState = Open, issueRefBody = ""}
    , contextSpec = M.Spec{M.specSource = FromProposal, M.specMilestone = Nothing, M.specCriteria = [], M.specNotJudged = [], M.specProposal = Nothing, M.specChampionLines = [], M.specOrganization = Nothing, M.specNotes = []}
    , contextDelivery = [aComment 1 "The SDK is delivered."]
    , contextLater = [aComment 2 "It is tagged v1.0.0."]
    , contextOthers = [OtherComment{otherAuthor = "acme-pay", otherUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/1#issuecomment-2"}]
    , contextTargets = []
    }

-- | A comment of the grantee's, with its id and text.
aComment :: Int -> Text -> ReportComment
aComment ident body = ReportComment{reportId = ident, reportAuthor = "grantee", reportCreatedAt = posixSecondsToUTCTime 0, reportEditedAt = Nothing, reportUrl = "", reportBody = body}
