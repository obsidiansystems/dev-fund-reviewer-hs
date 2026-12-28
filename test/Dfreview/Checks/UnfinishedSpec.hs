-- | Tests of the lines of a report that are still to be filled in.
module Dfreview.Checks.UnfinishedSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.TestInput (inputOnDisk)
import Dfreview.Checks.Unfinished (unfinishedChecks, unfinishedLines)
import Dfreview.Config.Rules (Rule (..))
import Dfreview.Types.Check (Check (..), Severity (..), Status (..))
import Dfreview.Types.Milestone (Context (..), ReportComment (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "unfinishedLines" $ do
    it "reads TODO, TBD or TBA, alone or before a mark, at the start of a line, a list item, a table cell or a bracket, and after a colon or a dash" $
      filter (null . unfinishedLines) ["TBD", "- **TODO**: link the demo", "| 2 workshops | TBA |", "The audit (TBD) is next.", "[TODO — link to the demo]", "Case study: TBA.", "Case study — TBA"]
        `shouldBe` []
    it "reads the marks of a template that nobody filled in, also one that GitHub takes for a tag and hides" $
      concatMap unfinishedLines ["The run is at <<< FILL: link >>>.", "- [Demo](<<<link>>>)", "- <FILL IN: the team>", "- \\<TODO: 2 links>", "It is live since <TBD>.", "| Audit | <TBA> |", "FILL IN: the date", "FILL: the version", "Fill: the version", "The <TODOList> shows them."]
        `shouldBe` [(1, "The run is at <<< FILL: link >>>."), (1, "[Demo](<<<link>>>)"), (1, "<FILL IN: the team>"), (1, "<TODO: 2 links>"), (1, "It is live since <TBD>."), (1, "| Audit | <TBA> |"), (1, "FILL IN: the date"), (1, "FILL: the version")]
    it "reads TBD and TBA before more words too, but not TODO, as in \"TODO app\"" $
      concatMap unfinishedLines ["| Audit | TBD by the end of August |", "The workshops (TBA in August)", "TODO app"]
        `shouldBe` [(1, "| Audit | TBD by the end of August |"), (1, "The workshops (TBA in August)")]
    it "gives of a long line only the sentences that hold the word, as a reader sees them" $
      unfinishedLines "The guide is out. **Demo:** [TODO]. It runs on `DevNet`. TBD: the audit."
        `shouldBe` [(1, "Demo: [TODO]. TBD: the audit.")]
    it "takes no such word within a sentence, in small letters or as part of a name or a list of words" $
      concatMap unfinishedLines ["No TODO is left in the code.", "- todo", "TODOs: none", "TODO.md", "TODO-list", "TODO/FIXME: none", "TODO, FIXME and HACK are gone.", "| Status | A placeholder |"]
        `shouldBe` []
    it "takes none in code, in a quote of someone else or in text a reader does not see" $
      concatMap unfinishedLines ["- `TODO` is gone from the code", "```\nTODO: test\n```", "Output:\n\n    TODO: test", "> TBD", "<!-- TBD -->"]
        `shouldBe` []
    it "gives the line's number in the comment, also of an item in a nested list" $
      unfinishedLines "Delivered.\n\n- Docs\n    - Guide: TBD" `shouldBe` [(4, "Guide: TBD")]
  describe "unfinishedChecks" $ do
    it "makes each such line of every delivery comment a minor finding, though the rule is major, that names the line and quotes it" $ do
      input <- inputOnDisk ["Delivered.\nAdoption: TBD", "| Case study | TBA |"] []
      let rule = Rule{ruleId = "MS-DELIVERY", ruleSeverity = Major, ruleTitle = "Delivery report"}
          found = unfinishedChecks input{inputRules = Map.singleton "MS-DELIVERY" rule}
      map checkDetail found
        `shouldBe` ["Line 2 of the delivery report is still to be filled in: \"Adoption: TBD\".", "Line 1 of the delivery report is still to be filled in: \"| Case study | TBA |\"."]
      [(checkRule one, checkStatus one, checkSeverity one, checkLine one) | one <- found]
        `shouldBe` [("MS-DELIVERY", Fail, Minor, Just 2), ("MS-DELIVERY", Fail, Minor, Just 1)]
      map checkUrl found `shouldBe` map (Just . reportUrl) (contextDelivery (inputContext input))
    it "cuts the quoted words at 200 characters" $ do
      input <- inputOnDisk ["Audit: TBD" <> T.replicate 200 "!"] []
      map checkDetail (unfinishedChecks input)
        `shouldBe` ["Line 1 of the delivery report is still to be filled in: \"Audit: TBD" <> T.replicate 189 "!" <> "…\"."]
