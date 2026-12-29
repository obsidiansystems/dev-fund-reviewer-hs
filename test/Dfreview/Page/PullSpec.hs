-- | Tests of the files that the page of a pull request starts with, and of
-- the files and commits that the page of a comparison starts with.
module Dfreview.Page.PullSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Result (..), Value (..), fromJSON, object, toJSON, (.=))
import Data.Aeson.Types (Pair)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Page (Page (..))
import Dfreview.Page.Pull (comparisonLines, withChangedFiles)
import Dfreview.Page.TestPage (textPage)
import Dfreview.StandIn (Answers, Call (..), asking, proposalPull, recorded)
import Test.Hspec

spec :: Spec
spec = do
  describe "withChangedFiles" $ do
    let textOf answers = snd . fst <$> pageAt pullUrl answers
        listed = "Files changed\nsrc/widget.ts: added, 12 additions, 0 deletions\nREADME.md: modified, 1 addition, 3 deletions\n\nAdd the widget"
    it "starts the page of a merged or a closed pull request with its files, what became of each and how many lines it gained and lost" $
      forM_ [merged, closed] $ \state ->
        pageAt pullUrl (changing 2 state [widgetFile, readmeFile]) `shouldReturn` ((pullUrl, listed), asked)
    it "gives no counts of lines while the pull request is open" $
      textOf (changing 2 [] [widgetFile, readmeFile]) `shouldReturn` "Files changed\nsrc/widget.ts: added\nREADME.md: modified\n\nAdd the widget"
    it "names no file when the pull request changes none" $
      textOf (changing 0 merged []) `shouldReturn` "Files changed\n\nAdd the widget"
    it "lists the files alone when GitHub does not say how many there are" $
      textOf (changing 2 (("changed_files" .= Null) : merged) [widgetFile, readmeFile]) `shouldReturn` listed
    it "says how many files there are after the hundred that it lists" $ do
      let afterList count = drop 101 . T.lines <$> textOf (changing count merged (replicate 100 widgetFile))
      afterList 100 `shouldReturn` ["", "Add the widget"]
      afterList 101 `shouldReturn` ["1 more file", "", "Add the widget"]
      afterList 130 `shouldReturn` ["30 more files", "", "Add the widget"]
    it "lists them at the address of one of its tabs or of one comment too, and asks GitHub nothing about a page of some of its commits or about another page" $ do
      forM_ ["/files", "#issuecomment-5"] $ \rest ->
        pageAt (pullUrl <> rest) (changing 2 merged [widgetFile, readmeFile]) `shouldReturn` ((pullUrl <> rest, listed), asked)
      forM_
        [ pullUrl <> "/commits/abc123"
        , pullUrl <> "/files/abc123..def456"
        , "https://github.com/acme/widget/issues/7#issuecomment-5"
        , "https://team.example/acme/widget/pull/7"
        ]
        $ \address ->
          pageAt address (changing 2 merged [widgetFile, readmeFile]) `shouldReturn` ((address, "Add the widget"), [])
    it "leaves the page as it is when GitHub gives no pull request or no list of its files" $
      forM_ asked $ \lost ->
        textOf (\call -> if callPath call == lost then (500, Null) else changing 1 merged [widgetFile] call) `shouldReturn` "Add the widget"
    it "starts the page of a comparison with its files and its commits, and leaves the page as it is when GitHub does not give them" $ do
      let address = "https://github.com/acme/widget/compare/%40acme/widget%401.0.0%2B1...main?expand=1"
          starting answer = pageAt address (const answer)
          compared = ["/repos/acme/widget/compare/%40acme/widget%401.0.0%2B1...main"]
      starting (200, comparing [readmeFile] [widgetCommit])
        `shouldReturn` ((address, "Files changed\nREADME.md: modified, 1 addition, 3 deletions\n\nCommits\n0123456789ab Add the widget (#7)\n\nAdd the widget"), compared)
      starting (404, Null) `shouldReturn` ((address, "Add the widget"), compared)

  describe "comparisonLines" $ do
    let linesOf files commits = comparisonLines <$> fromJSON (comparing files commits)
    it "lists the files as those of a merged pull request, and then the commits, each by the start of its hash and the first line of its message" $
      linesOf [widgetFile, readmeFile] [widgetCommit, readmeCommit]
        `shouldBe` Success
          [ "Files changed"
          , "src/widget.ts: added, 12 additions, 0 deletions"
          , "README.md: modified, 1 addition, 3 deletions"
          , ""
          , "Commits"
          , "0123456789ab Add the widget (#7)"
          , "fedcba987654 Describe it"
          ]
    it "names no file and no commit when the two versions are the same" $
      linesOf [] [] `shouldBe` Success ["Files changed", "", "Commits"]
    it "says before the commits how many older ones GitHub does not list" $ do
      let listed = "0123456789ab Add the widget (#7)"
          afterFiles total = drop 2 . comparisonLines <$> fromJSON (object ["files" .= ([] :: [Value]), "commits" .= [widgetCommit], "total_commits" .= (total :: Int)])
      map afterFiles [1, 2, 251]
        `shouldBe` map Success [["Commits", listed], ["Commits", "1 older commit", listed], ["Commits", "250 older commits", listed]]

-- | The address and the text of a page at this address with the files of its
-- pull request or of its comparison, when GitHub answers so, and the paths
-- that GitHub was asked for.
pageAt :: Text -> Answers -> IO ((Text, Text), [Text])
pageAt address answers = asking answers $ \gh -> do
  page <- withChangedFiles gh (textPage address "Add the widget")
  pure (pageAddress page, pageText page)

-- | The address of a pull request's page.
pullUrl :: Text
pullUrl = "https://github.com/acme/widget/pull/7"

-- | What GitHub is asked about that pull request.
asked :: [Text]
asked = ["/repos/acme/widget/pulls/7", "/repos/acme/widget/pulls/7/files?per_page=100"]

-- | What GitHub answers about a pull request that changes so many files, open
-- but for these fields, and about the list of its files.
changing :: Int -> [Pair] -> [Value] -> Answers
changing count fields files call
  | "/files?" `T.isInfixOf` callPath call = (200, toJSON files)
  | otherwise = (200, proposalPull 7 (("changed_files" .= count) : fields))

-- | The fields of a pull request that was merged, and of one that was closed
-- without a merge.
merged, closed :: [Pair]
merged = ("merged_at" .= String "2026-11-02T00:00:00Z") : closed
closed = ["state" .= String "closed"]

-- | GitHub's comparison with these files and these commits.
comparing :: [Value] -> [Value] -> Value
comparing files commits = object ["files" .= files, "commits" .= commits, "total_commits" .= length commits]

-- | Two commits, as GitHub lists them.
widgetCommit, readmeCommit :: Value
widgetCommit = recorded "{\"sha\": \"0123456789abcdef0123456789abcdef01234567\", \"commit\": {\"message\": \"Add the widget (#7)\\n\\nIt closes #3.\"}}"
readmeCommit = recorded "{\"sha\": \"fedcba9876543210fedcba9876543210fedcba98\", \"commit\": {\"message\": \"Describe it\"}}"

-- | Two files, as GitHub lists them.
widgetFile, readmeFile :: Value
widgetFile = recorded "{\"filename\": \"src/widget.ts\", \"status\": \"added\", \"additions\": 12, \"deletions\": 0}"
readmeFile = recorded "{\"filename\": \"README.md\", \"status\": \"modified\", \"additions\": 1, \"deletions\": 3}"
