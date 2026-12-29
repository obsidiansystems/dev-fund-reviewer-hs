-- | "Dfreview.Types.Sandbox": the network a run had, as its record and the
-- comment give it, how the run ended in the comment's words, and the id and
-- the subject of a run that the review makes by itself.
module Dfreview.Types.SandboxSpec (spec) where

import Data.Aeson (eitherDecode)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Milestone (Target (..))
import Dfreview.Types.Sandbox (Network (..), RunRecord (..), networkWords, ownIdOf, runText, subjectOf)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Types.Sandbox" $ do
  it "reads a run's network by its word in the record, that of a fetch and the two that an older build wrote" $
    map eitherDecode ["\"package-sources\"", "\"offline\"", "\"localnet\""]
      `shouldBe` map Right [PackageSources, Offline, Localnet]

  describe "networkWords" $
    it "names the step with the network for a run that ended in its fetch, and the network alone for any other" $
      map networkWords [PackageSources, Offline, Localnet]
        `shouldBe` ["in the step that fetches its dependencies, with access to approved package sources only", "with no network", "on the review's LocalNet"]

  describe "runText" $
    it "says of a run that ended well with its fetch that nothing was built or tested, of one whose test command did that no test was counted, and of one that failed in its fetch neither" $
      map runText [fetched, fetched{recordNetwork = Offline}, fetched{recordExit = Just 1}]
        `shouldBe` ["exit 0, nothing was built or tested", "exit 0, no test was counted", "exit 1"]

  describe "ownIdOf" $
    it "joins the kind of the subject and the first eight digits of its digest, so that another subject or another kind gives another id" $
      map (uncurry ownIdOf) [("repo", "acme/sdk at abc123"), ("repo", "acme/sdk at def456"), ("package", "acme/sdk at abc123")]
        `shouldBe` ["repo-a13e291e", "repo-f8236dbb", "package-a13e291e"]

  describe "subjectOf" $
    it "names a delivered repository at its commit, and not how that commit was chosen" $
      map subjectOf [Target "acme/sdk" "abc123" "tag v1.2.0" False True [], Target "acme/cli" "def456" "branch head" True False []]
        `shouldBe` ["acme/sdk at abc123", "acme/cli at def456"]

-- | A run that ended well with its fetch, as that of a Python project
-- without pytest does: its plan names the test command all the same.
fetched :: RunRecord
fetched =
  RunRecord
    { recordId = "repo-a13e291e"
    , recordRepo = "acme/sdk at abc123"
    , recordSha = "abc123"
    , recordCommand = "pytest"
    , recordStatus = Pass
    , recordDetail = "the project has no build or test command that the review runs"
    , recordExit = Just 0
    , recordTimedOut = False
    , recordNetwork = PackageSources
    , recordTests = Nothing
    , recordLog = Nothing
    }
