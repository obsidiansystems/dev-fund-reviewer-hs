-- | "Dfreview.Types.Milestone": the context, as later jobs read it back
-- from @checks.json@.
module Dfreview.Types.MilestoneSpec (spec) where

import Data.Aeson (Value (..), eitherDecode, encode, toJSON)
import Data.Aeson.KeyMap qualified as KeyMap
import Dfreview.Types.Milestone (Context (..), IssueRef (..), IssueState (..), OtherComment (..), SpecSource (..))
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

-- | A context with one comment by another account, and no criteria,
-- report or targets.
aContext :: Context
aContext =
  Context
    { contextIssue = IssueRef{issueRefNumber = 1, issueRefTitle = "Milestone 1", issueRefUrl = "", issueRefState = Open, issueRefBody = ""}
    , contextSpec = M.Spec{M.specSource = FromProposal, M.specMilestone = Nothing, M.specCriteria = [], M.specNotJudged = [], M.specProposal = Nothing, M.specChampionLines = [], M.specOrganization = Nothing, M.specNotes = []}
    , contextDelivery = []
    , contextLater = []
    , contextOthers = [OtherComment{otherAuthor = "acme-pay", otherUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/1#issuecomment-2"}]
    , contextTargets = []
    }
