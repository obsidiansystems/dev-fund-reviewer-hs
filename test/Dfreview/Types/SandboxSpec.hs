-- | "Dfreview.Types.Sandbox": the id and the subject of a run that the
-- review makes by itself.
module Dfreview.Types.SandboxSpec (spec) where

import Dfreview.Types.Milestone (Target (..))
import Dfreview.Types.Sandbox (ownIdOf, subjectOf)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Types.Sandbox" $ do
  describe "ownIdOf" $
    it "joins the kind of the subject and the first eight digits of its digest, so that another subject or another kind gives another id" $
      map (uncurry ownIdOf) [("repo", "acme/sdk at abc123"), ("repo", "acme/sdk at def456"), ("package", "acme/sdk at abc123")]
        `shouldBe` ["repo-a13e291e", "repo-f8236dbb", "package-a13e291e"]

  describe "subjectOf" $
    it "names a delivered repository at its commit, and not how that commit was chosen" $
      map subjectOf [Target "acme/sdk" "abc123" "tag v1.2.0" False True [], Target "acme/cli" "def456" "branch head" True False []]
        `shouldBe` ["acme/sdk at abc123", "acme/cli at def456"]
