-- | The @### Findings from the code checks@ section: the checks that did
-- not pass, grouped by severity, each with its finding id; then the other
-- checks in folds of their own, so every check has a line and the
-- findings stay at the top.
module Dfreview.Post.Render.Checks (findingsSection, checkGroup, checkWords) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Post.Escape (plain, prose)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Types.Artifacts (StaticAnalysisArtifact (..))
import Dfreview.Types.Check (Check (..), Severity (..), Status (..), findingId)

-- | The severity of a finding, as the section names it.
severityWord :: Severity -> Text
severityWord = \case
  Blocker -> "Blocker"
  Major -> "Major"
  Minor -> "Minor"
  Info -> "Note"

-- | The section, as lines.
findingsSection :: ReviewData -> [Text]
findingsSection review = heading <> [""] <> failedLines <> folds
  where
    checks = checksChecks (reviewChecks review)
    failed = [c | c <- checks, checkStatus c == Fail]
    unverified = [c | c <- checks, checkStatus c == Unverified]
    passed = [c | c <- checks, checkStatus c == Pass]
    heading = ["### " <> findingsTitle <> " (" <> T.pack (show (length failed)) <> ")"]
    failedLines
      | null failed = [if null unverified then "No failed checks." else "No findings.", ""]
      | otherwise = concatMap group [Blocker, Major, Minor, Info] <> [""]
    group severity = case [c | c <- failed, checkSeverity c == severity] of
      [] -> []
      group' -> ["**" <> severityWord severity <> "**", ""] <> map line group'
    folds = fold unverified <> fold passed
    fold [] = []
    fold cs@(c : _) =
      ["<details><summary>" <> checkGroup c <> " (" <> T.pack (show (length cs)) <> ")</summary>", ""]
        <> map line cs
        <> ["", "</details>", ""]
    line check = "- `" <> findingId check <> "` " <> checkWords check

-- | The section's title, before its count of findings.
findingsTitle :: Text
findingsTitle = "Findings from the code checks"

-- | The group a check's line stands in, in the words of the headings that
-- name it, without their counts: the section's title and the severity of
-- a finding, or the title of the fold of any other check. The grader's
-- sheet shows them before the line ("Dfreview.Eval.Sheet.Reveal").
checkGroup :: Check -> Text
checkGroup check = case checkStatus check of
  Fail -> findingsTitle <> ", " <> severityWord (checkSeverity check)
  Unverified -> "Checks that could not finish"
  Pass -> "Passed checks"

-- | A check's words after its id, as its line shows them: a finding's
-- detail and the rule it failed; in a fold, the check's subject, its
-- detail and its rule. The grader's sheet shows a check in these words
-- ("Dfreview.Eval.Sheet.Reveal").
checkWords :: Check -> Text
checkWords check
  | checkStatus check == Fail = sentence (plain 900 (checkDetail check)) <> ruleOf check
  | otherwise =
      "**"
        <> plain 140 (checkSubject check)
        <> ".** "
        <> sentence (shown 400 (checkDetail check))
        <> ruleOf check
  where
    shown = if checkRule check `elem` proseRules then prose else plain

-- | The rules whose detail is the bot's own words and the logins GitHub
-- gave, so that an account it puts in backquotes is code, as in the
-- header. Any other rule's detail can hold a submission's words, and is
-- plain.
proseRules :: [Text]
proseRules = ["MS-DELIVERY"]

-- | The rule a check failed, as a tool rule.
ruleOf :: Check -> Text
ruleOf check = " " <> checkRule check <> ", a tool rule"
