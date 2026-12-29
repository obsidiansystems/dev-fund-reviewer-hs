-- | Which two versions list_changes has GitHub compare, and what it tells the
-- model when there is no comparison to give.
module Dfreview.Agent.Tools.ChangesSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Key, Value (..), object, toJSON, (.=))
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Agent.Canned (facts, noSources)
import Dfreview.Agent.Pass (Tool (..))
import Dfreview.Agent.State (emptyState)
import Dfreview.Agent.Tools.Changes (listChangesTool)
import Dfreview.Agent.Wire (failure, isFailure)
import Dfreview.Types.Milestone (Context (..), Target (..))
import Dfreview.Types.Milestone qualified as M
import Dfreview.Types.TestMilestone (milestone, openProposal)
import Dfreview.Verify.Sources (Facts (..), Sources (..))
import Test.Hspec

spec :: Spec
spec =
  describe "listChangesTool" $ do
    let comparedAs versions =
          ( "repos/acme/widget/compare/" <> versions
          , object ["files" .= ([] :: [Value]), "commits" .= ([] :: [Value]), "total_commits" .= Number 0]
          )
        listOf versions =
          object
            [ "url" .= ("https://github.com/acme/widget/compare/" <> versions)
            , "file_count" .= Number 0
            , "commit_count" .= Number 0
            , "changes" .= String "<data origin=\"code\">\nFiles changed\n\nCommits\n\n</data>"
            ]

    it "compares the last commit dated before the day of the merge with the delivered commit when the call names no version" $
      listing [lastBefore "2026-05-01" [mayCommit], comparedAs (mayCommit <> "..." <> delivered)] merged [("from", ""), ("to", "")]
        `shouldReturn` listOf (mayCommit <> "..." <> delivered)

    it "starts from the day of the merge also when the call names only the version to end at" $
      listing [lastBefore "2026-05-01" [mayCommit], comparedAs (mayCommit <> "...v1.1.0")] merged [("from", ""), ("to", "v1.1.0")]
        `shouldReturn` listOf (mayCommit <> "...v1.1.0")

    it "compares the versions that the call names, each a tag, a commit or a day, with a tag's name escaped for the address"
      $ forM_
        [ ("v1.0.0", "cli/v1.1.0", "v1.0.0...cli/v1.1.0")
        , ("@acme/widget@1.0.0", mayCommit, "%40acme/widget%401.0.0..." <> mayCommit)
        , ("2026-05-01", "2026-06-01", mayCommit <> "..." <> juneCommit)
        ]
      $ \(from, to, versions) ->
        listing [lastBefore "2026-05-01" [mayCommit], lastBefore "2026-06-01" [juneCommit], comparedAs versions] merged [("from", from), ("to", to)]
          `shouldReturn` listOf versions

    it "finds a delivered repository whatever the letter case of its name, and refuses any other" $ do
      listing [comparedAs ("v1.0.0..." <> delivered)] merged [("repo", "Acme/Widget"), ("from", "v1.0.0")] `shouldReturn` listOf ("v1.0.0..." <> delivered)
      listing [] merged [("repo", "other/project"), ("from", "v1.0.0")] `shouldReturn` failure "the review read no repository named other/project"

    it "asks for a version to start from when the proposal is not merged" $ do
      listing [] (reviewOf openProposal) [] `shouldReturn` failure "the day on which the proposal was merged is not known: give from"
      listing [comparedAs ("v1.0.0..." <> delivered)] (reviewOf openProposal) [("from", "v1.0.0")] `shouldReturn` listOf ("v1.0.0..." <> delivered)

    it "says so when the repository has no commit dated before the day" $
      listing [lastBefore "2026-05-01" []] merged [] `shouldReturn` failure "acme/widget has no commit dated before 2026-05-01"

    it "refuses a name with two dots in a row, which a range and a step up the path have" $ do
      listing [] merged [("from", "v1.0.0...v1.1.0")] `shouldReturn` failure "no version is named v1.0.0...v1.1.0: give one tag, commit or day"
      listing [] merged [("from", "v1.0.0"), ("to", "../v1.1.0")] `shouldReturn` failure "no version is named ../v1.1.0: give one tag, commit or day"

    it "says which of its reads failed, and why" $ do
      listing [] merged [] `shouldReturn` failure "the commits of acme/widget before 2026-05-01 could not be read: not found"
      listing [] merged [("from", "v1.0.0"), ("to", "v1.1.0")] `shouldReturn` failure "the comparison https://github.com/acme/widget/compare/v1.0.0...v1.1.0 could not be read: not found"

    it "answers with an error when GitHub's answer is no comparison" $ do
      answer <- listing [("repos/acme/widget/compare/v1.0.0...v1.1.0", object [])] merged [("from", "v1.0.0"), ("to", "v1.1.0")]
      answer `shouldSatisfy` isFailure

-- | What list_changes answers to a call for acme/widget, or for the
-- repository the fields name, when GitHub has these answers to these paths
-- and no other.
listing :: [(Text, Value)] -> Facts -> [(Key, Text)] -> IO Value
listing answers given fields =
  snd <$> toolRun listChangesTool (emptyState sources given False) (object [key .= value | (key, value) <- ("repo", "acme/widget") : fields])
  where
    sources = noSources{sourceGitHub = \path -> pure (maybe (Left "not found") Right (lookup path answers))}

-- | GitHub's answer to the question for the last commit dated before a day in
-- the history of the delivered commit: these commits.
lastBefore :: Text -> [Text] -> (Text, Value)
lastBefore day shas =
  ( "repos/acme/widget/commits?sha=" <> delivered <> "&until=" <> day <> "T00:00:00Z&per_page=1"
  , toJSON [object ["sha" .= sha, "commit" .= object ["message" .= String "Add the widget"]] | sha <- shas]
  )

-- | The delivered commit, and the last ones before May and before June.
delivered, mayCommit, juneCommit :: Text
delivered = "0123456789abcdef0123456789abcdef01234567"
mayCommit = "aaaa456789abcdef0123456789abcdef01234567"
juneCommit = "bbbb456789abcdef0123456789abcdef01234567"

-- | A review whose proposal was merged on 1 May 2026.
merged :: Facts
merged = reviewOf openProposal{M.proposalMergedAt = Just (UTCTime (fromGregorian 2026 5 1) 0)}

-- | A review that has this proposal and delivers acme/widget.
reviewOf :: M.Proposal -> Facts
reviewOf proposal =
  facts
    { factsContext =
        (factsContext facts)
          { contextSpec = milestone{M.specProposal = Just proposal}
          , contextTargets = [Target{targetRepo = "acme/widget", targetSha = delivered, targetHow = "", targetGuessed = False, targetBeforeReport = True, targetAlsoNamed = []}]
          }
    }
