-- | The posting policy's pure decisions: the links a comment keeps, who a
-- run tags, and what refuses a comment.
module Dfreview.Post.PolicySpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (commentMarker)
import Dfreview.Post.Policy
import Dfreview.State (withState)
import Dfreview.Types.People (TagRule (..), Tagging (..))
import Dfreview.Types.State (emptyState)
import Test.Hspec

tagging :: Tagging
tagging =
  Tagging
    { taggingMaxTags = 3
    , taggingAreas = Map.fromList [("sig", ["listed-one", "grantee-one"])]
    , taggingTopics = []
    , taggingNever = ["never-one"]
    }

validBody :: Text
validBody = withState (emptyState 12) "\n## Milestone review"

spec :: Spec
spec = do
  describe "linkProblems" $ do
    let allowed = Set.fromList ["https://allowed.example/x"]

    it "finds nothing in a comment that links only confirmed sources and shows other addresses as code" $
      linkProblems allowed "see [the docs](<https://allowed.example/x>) and `https://evil.example/y`" `shouldBe` []

    it "names a Markdown link and a bare address that are not confirmed sources" $ do
      let problems = linkProblems allowed "line one\nsee [evil](https://evil.example/y)\nand https://bare.example/z here"
      length problems `shouldBe` 2
      problems `shouldSatisfy` any (T.isInfixOf "line 2 links https://evil.example/y")
      problems `shouldSatisfy` any (T.isInfixOf "https://bare.example/z")

    it "names a link in HTML that is not a confirmed source" $
      linkProblems allowed "see <a href=\"https://evil.example/y\">the docs</a> and <a href=\"https://allowed.example/x\">these</a>"
        `shouldBe` ["line 1 links https://evil.example/y, which is not a source the final check confirmed"]

  describe "chooseTags" $ do
    it "puts a champion first, leaves the grantee out, and skips who was tagged before" $ do
      let plan =
            chooseTags
              tagging
              ["champ-one"]
              ["grantee-one"]
              ["listed-one"]
              ["sig"]
              [("A1", "The tool handles errors.")]
      tagPlanTags plan `shouldBe` ["champ-one", "listed-one"]
      tagPlanFresh plan `shouldBe` ["champ-one"]
      tagPlanItems plan `shouldBe` ["A1"]

    it "tags at most three people" $ do
      let plan =
            chooseTags
              tagging
              ["champ-one", "champ-two", "champ-three", "champ-four"]
              []
              []
              []
              [("A1", "The tool handles errors.")]
      length (tagPlanTags plan) `shouldBe` 3
      tagPlanTags plan `shouldBe` ["champ-one", "champ-two", "champ-three"]

    it "tags at most as many people as the tagging list's max_tags" $ do
      let plan =
            chooseTags
              tagging{taggingMaxTags = 2}
              ["champ-one", "champ-two", "champ-three"]
              []
              []
              []
              [("A1", "The tool handles errors.")]
      tagPlanTags plan `shouldBe` ["champ-one", "champ-two"]

    it "never tags a champion the tagging list never tags" $ do
      let plan =
            chooseTags
              tagging
              ["never-one", "champ-one"]
              []
              []
              []
              [("A1", "The tool handles errors.")]
      tagPlanTags plan `shouldBe` ["champ-one"]

    it "tags nobody and posts no cc when no criterion has a heads-up" $ do
      let plan =
            chooseTags
              tagging
              ["champ-one"]
              ["grantee-one"]
              []
              ["sig"]
              []
      tagPlanTags plan `shouldBe` []
      ccComment plan `shouldBe` Nothing

  describe "allowedTags" $ do
    it "allows the champions and everyone on the tagging list, never a grantee or a login the list never tags" $ do
      let listed = tagging{taggingTopics = [TagRule{tagRuleMatch = "audit", tagRuleLogins = ["topic-one"]}]}
      allowedTags listed ["champ-one", "never-one"] ["grantee-one"] `shouldBe` ["champ-one", "listed-one", "topic-one"]

  describe "checkPublish" $ do
    it "accepts a comment that starts with the marker, names the issue and mentions nobody" $
      checkPublish 12 ["champ-one"] validBody Nothing `shouldBe` []

    it "refuses a comment without the marker" $
      checkPublish 12 ["champ-one"] (T.replace commentMarker "not the marker" validBody) Nothing
        `shouldSatisfy` any (T.isInfixOf "marker")

    it "refuses a live mention" $
      checkPublish 12 ["champ-one"] (validBody <> "\nHello @someone.") Nothing
        `shouldSatisfy` any (T.isInfixOf "mentions")

    it "refuses a line that starts with a command" $
      checkPublish 12 ["champ-one"] (validBody <> "\n/verify") Nothing
        `shouldSatisfy` any (T.isInfixOf "command")

  describe "ccComment" $ do
    it "is Nothing when no one is tagged for the first time" $
      ccComment TagPlan{tagPlanTags = ["champ-one"], tagPlanFresh = [], tagPlanItems = []}
        `shouldBe` Nothing

    it "opens with a cc line naming each freshly tagged person" $ do
      let result = ccComment TagPlan{tagPlanTags = ["champ-one"], tagPlanFresh = ["champ-one"], tagPlanItems = ["A1"]}
      result `shouldSatisfy` maybe False (T.isPrefixOf "cc @champ-one")

    it "names the heads-up criteria in the body" $ do
      let result = ccComment TagPlan{tagPlanTags = ["champ-one"], tagPlanFresh = ["champ-one"], tagPlanItems = ["A1", "A2"]}
      result `shouldSatisfy` maybe False (T.isInfixOf "A1")
