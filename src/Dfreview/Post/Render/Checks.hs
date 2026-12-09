-- | The @### Findings from the code checks@ section: the checks that did
-- not pass, grouped by severity, each with its finding id; then the other
-- checks in folds of their own, so every check has a line and the
-- findings stay at the top.
module Dfreview.Post.Render.Checks (findingsSection) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Post.Escape (plain)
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
    heading = ["### Findings from the code checks (" <> T.pack (show (length failed)) <> ")"]
    failedLines
      | null failed = [if null unverified then "No failed checks." else "No findings.", ""]
      | otherwise = concatMap group [Blocker, Major, Minor, Info] <> [""]
    group severity = case [c | c <- failed, checkSeverity c == severity] of
      [] -> []
      group' -> ["**" <> severityWord severity <> "**", ""] <> map findingLine group'
    folds = fold "Checks that could not finish" unverified <> fold "Passed checks" passed
    fold title cs
      | null cs = []
      | otherwise =
          ["<details><summary>" <> title <> " (" <> T.pack (show (length cs)) <> ")</summary>", ""]
            <> map foldLine cs
            <> ["", "</details>", ""]

-- | A finding's line: its id, its detail, and the rule it failed.
findingLine :: Check -> Text
findingLine check =
  "- `" <> findingId check <> "` " <> sentence (plain 900 (checkDetail check)) <> ruleOf check

-- | A check in a fold: its id, its subject and its detail.
foldLine :: Check -> Text
foldLine check =
  "- `"
    <> findingId check
    <> "` **"
    <> plain 140 (checkSubject check)
    <> ".** "
    <> sentence (plain 400 (checkDetail check))
    <> ruleOf check

-- | The rule a check failed, as a tool rule.
ruleOf :: Check -> Text
ruleOf check = " " <> checkRule check <> ", a tool rule"
