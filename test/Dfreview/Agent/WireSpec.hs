-- | What the model reads of a tool's answer.
module Dfreview.Agent.WireSpec (spec) where

import Data.Aeson (Key, Value, object, toJSON, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Canned (noSources)
import Dfreview.Agent.Tools.Answers (filesAnswer, searchAnswer)
import Dfreview.Agent.Tools.Common (block, teamText)
import Dfreview.Agent.Wire (Call (..), isCut, jsonText, toolText)
import Dfreview.Verify.Sources (Sources (..))
import Dfreview.Workspace (Hit (..))
import Test.Hspec

spec :: Spec
spec = describe "toolText and isCut" $ do
  it "gives a short answer whole" $ do
    let found = searchAnswer "s1" [Hit{hitPath = "src/Main.hs", hitLine = 3, hitText = "import Data.Text (Text)"}]
    toolText (call "search_code" [("repo", "acme/widget"), ("words", "Data.Text")]) found `shouldBe` jsonText found

  it "gives a proposal of 1,000 lines whole, since the model cannot read it in parts" $ do
    let milestone = object ["proposal" .= teamLines 1_000]
    toolText (call "read_milestone" []) milestone `shouldBe` jsonText milestone

  it "counts characters and not bytes, so a proposal of 150,000 characters of three bytes each is given whole" $ do
    let milestone = object ["proposal" .= T.replicate 150_000 "字"]
    toolText (call "read_milestone" []) milestone `shouldBe` jsonText milestone

  it "cuts a long answer at 200,000 characters and asks the model to narrow the request" $ do
    let listed = filesAnswer noSources{sourceFiles = const (Just ["packages/app/src/module" <> show n <> "/index.ts" | n <- [1 .. 30_000 :: Int]])} "acme/big" ""
    afterCut (call "list_files" [("repo", "acme/big"), ("prefix", "")]) listed `shouldBe` Just "\\n</data>\n[The answer was cut here. Narrow the request.]"

  it "closes a data block that the cut left open" $ do
    let found = searchAnswer "s1" [Hit{hitPath = "public/app.min.js", hitLine = 1, hitText = T.replicate 900_000 "x"}]
    afterCut (call "search_code" [("repo", "acme/widget"), ("words", "x")]) found `shouldBe` Just "\\n</data>\n[The answer was cut here. Narrow the request.]"

  it "closes no data block when the last one ended before the cut" $ do
    let listed = toJSON [block "team" "v1.0.0", T.replicate 300_000 "x"]
    afterCut (call "github_releases" [("repo", "acme/widget")]) listed `shouldBe` Just "\n[The answer was cut here.]"

  it "asks the model to narrow a request that gives a range of lines" $ do
    let lines' = object ["lines" .= block "code" (T.replicate 300_000 "x")]
    afterCut (call "read_file" [("repo", "acme/widget"), ("path", "public/app.min.js"), ("start_line", "1"), ("end_line", "")]) lines' `shouldBe` Just "\\n</data>\n[The answer was cut here. Narrow the request.]"

  it "asks the model to narrow a request that gives the version to start from" $ do
    let changes = object ["changes" .= block "code" (T.replicate 300_000 "x")]
    afterCut (call "list_changes" [("repo", "acme/widget"), ("from", "v1.0.0"), ("to", "")]) changes `shouldBe` Just "\\n</data>\n[The answer was cut here. Narrow the request.]"

  it "says only that an answer was cut when its call takes nothing that asks for less" $ do
    let report = object ["comments" .= [object ["id" .= (1 :: Int), "body" .= teamLines 3_000]]]
    afterCut (call "read_report" []) report `shouldBe` Just "\\n</data>\n[The answer was cut here.]"

  it "cuts an answer whose JSON is longer than 200,000 characters, and no shorter one" $
    [isCut (object ["text" .= T.replicate n "x"]) | n <- [199_989, 199_990]] `shouldBe` [False, True]

-- | A text of the team's of this many lines, as the model is shown it.
teamLines :: Int -> Value
teamLines n = teamText (T.unlines (replicate n "The SDK wraps the JSON Ledger API for .NET and is tested against LocalNet on every change to the main branch."))

-- | What the model reads after the first 200,000 characters of an answer, or
-- 'Nothing' when it does not read those whole.
afterCut :: Call -> Value -> Maybe Text
afterCut made answer = T.stripPrefix (T.take 200_000 (jsonText answer)) (toolText made answer)

-- | A call of a tool with these fields, each a string, as the model sends it.
call :: Text -> [(Key, Text)] -> Call
call tool fields = Call{callId = "c1", callTool = tool, callInput = object [key .= value | (key, value) <- fields]}
