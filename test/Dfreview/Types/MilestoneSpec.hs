-- | "Dfreview.Types.Milestone": the context, as later jobs read it back
-- from @checks.json@, the day on which its proposal was merged, and how the
-- review finds a comment in it and names it.
module Dfreview.Types.MilestoneSpec (spec) where

import Data.Aeson (Key, Object, ToJSON (..), Value (..), eitherDecode, encode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy (ByteString)
import Data.Text (Text)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Dfreview.Types.Milestone (Context (..), IssueRef (..), IssueState (..), ReportComment (..), SpecSource (..), commentName, commentWithId, contextMergeDay, criteriaProposal)
import Dfreview.Types.Milestone qualified as M
import Dfreview.Types.TestMilestone (openProposal)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Types.Milestone" $ do
  it "reads back a context as a job writes it" $
    eitherDecode (encode aContext) `shouldBe` Right aContext

  it "reads back a target with the other versions that the report names, and one an older build wrote, with no alsoNamed, as one with none" $ do
    let target = M.Target{M.targetRepo = "acme/sdk", M.targetSha = "abc124", M.targetHow = "tag v1.1.0", M.targetGuessed = False, M.targetBeforeReport = True, M.targetAlsoNamed = [M.NamedCommit{M.namedSha = "abc123", M.namedHow = "tag v1.0.0"}]}
    eitherDecode (encode target) `shouldBe` Right target
    eitherDecode "{\"repo\": \"acme/sdk\", \"sha\": \"abc124\", \"how\": \"tag v1.1.0\", \"guessed\": false, \"beforeReport\": true}"
      `shouldBe` Right target{M.targetAlsoNamed = []}

  it "reads a context an older build wrote, with no earlier or no others, as one with none" $ do
    eitherDecode (withoutField "earlier" aContext) `shouldBe` Right aContext{contextEarlier = []}
    eitherDecode (withoutField "others" aContext) `shouldBe` Right aContext{contextOthers = []}

  it "reads a context an older build wrote, with only the author and the address of each of its others, as one with none" $ do
    let bare = object ["author" .= String "acme-pay", "url" .= String "https://github.com/canton-foundation/canton-dev-fund/issues/1#issuecomment-3"]
    eitherDecode (changed (KeyMap.insert "others" (toJSON [bare, bare])) aContext) `shouldBe` Right aContext{contextOthers = []}

  it "reads a proposal an older build wrote, with no grant, as one with none" $
    eitherDecode (withoutField "grant" openProposal) `shouldBe` Right openProposal

  it "reads a criterion an older build wrote, with no raw, as one with none" $
    eitherDecode "{\"id\": \"A1\", \"kind\": \"acceptance\", \"line\": 1, \"text\": \"The tool runs.\"}"
      `shouldBe` Right M.Criterion{M.criterionId = "A1", M.criterionKind = M.Acceptance, M.criterionText = "The tool runs.", M.criterionRaw = Nothing, M.criterionLine = 1}

  describe "contextMergeDay" $
    it "gives the day on which the proposal was merged, and none for a proposal that is not merged or without one" $ do
      let mergeDay proposal = contextMergeDay aContext{contextSpec = (contextSpec aContext){M.specProposal = proposal}}
      map mergeDay [Just openProposal{M.proposalMergedAt = Just (posixSecondsToUTCTime 86_400)}, Just openProposal, Nothing]
        `shouldBe` [Just "1970-01-02", Nothing, Nothing]

  describe "criteriaProposal" $
    it "gives the proposal when the criteria were read from it, and none when they were read from the issue" $ do
      let readFrom source = criteriaProposal (contextSpec aContext){M.specSource = source, M.specProposal = Just openProposal}
      map readFrom [FromProposal, FromIssue "PR #12 has no section for Milestone 3"] `shouldBe` [Just openProposal, Nothing]

  describe "commentWithId" $
    it "finds a comment of the report, a later or an earlier one of the grantee's by its id, and none for the id of another account's comment" $
      map (fmap reportBody . commentWithId aContext) [1, 2, 3, 4]
        `shouldBe` [Just "The SDK is delivered.", Just "It is tagged v1.0.0.", Nothing, Just "The adoption report is submitted."]

  describe "commentName" $
    it "names the only comment of a report as the delivery report, each of two by its place, and a later or an earlier comment by its day" $ do
      let names ctx = map (commentName ctx) (contextDelivery ctx <> contextLater ctx <> contextEarlier ctx)
          byDay = ["the grantee's later comment of 1970-01-01", "the grantee's earlier comment of 1970-01-01"]
      names aContext `shouldBe` "the delivery report" : byDay
      names aContext{contextDelivery = [aComment 1 "The SDK is delivered.", aComment 3 "The guide is delivered."]}
        `shouldBe` ["delivery comment 1", "delivery comment 2"] <> byDay

-- | A record as a build older than this field wrote it.
withoutField :: ToJSON a => Key -> a -> ByteString
withoutField = changed . KeyMap.delete

-- | A record as an older build wrote it, whose fields differ by this change.
changed :: ToJSON a => (Object -> Object) -> a -> ByteString
changed change record = encode $ case toJSON record of
  Object written -> Object (change written)
  other -> other

-- | A context with a report, a later and an earlier comment of the
-- grantee's and one comment by another account, and no criteria or targets.
aContext :: Context
aContext =
  Context
    { contextIssue = IssueRef{issueRefNumber = 1, issueRefTitle = "Milestone 1", issueRefUrl = "", issueRefState = Open, issueRefBody = ""}
    , contextSpec = M.Spec{M.specSource = FromProposal, M.specMilestone = Nothing, M.specCriteria = [], M.specNotJudged = [], M.specProposal = Nothing, M.specChampionLines = [], M.specOrganization = Nothing, M.specNotes = []}
    , contextDelivery = [aComment 1 "The SDK is delivered."]
    , contextLater = [aComment 2 "It is tagged v1.0.0."]
    , contextEarlier = [aComment 4 "The adoption report is submitted."]
    , contextOthers = [(aComment 3 "We run the SDK."){reportAuthor = "acme-pay"}]
    , contextTargets = []
    }

-- | A comment of the grantee's, with its id and text.
aComment :: Int -> Text -> ReportComment
aComment ident body = ReportComment{reportId = ident, reportAuthor = "grantee", reportCreatedAt = posixSecondsToUTCTime 0, reportEditedAt = Nothing, reportUrl = "", reportBody = body}
