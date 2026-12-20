-- | The @### Findings from the code checks@ section: the checks that did
-- not pass, grouped by severity, each with its finding id; then the other
-- checks in folds of their own, so every check has a line and the
-- findings stay at the top.
module Dfreview.Post.Render.Checks (findingsSection, checkGroup, checkWords) where

import Data.List (partition)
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
    heading = ["### " <> findingsTitle <> " (" <> T.pack (show (length failed)) <> ")"]
    failedLines
      | null failed = [if null unverified then "No failed checks." else "No findings.", ""]
      | otherwise = concatMap group [Blocker, Major, Minor, Info] <> [""]
    group severity = case [c | c <- failed, checkSeverity c == severity] of
      [] -> []
      group' -> ["**" <> severityWord severity <> "**", ""] <> map line group'
    (guessed, unfinished) = partition checkAtGuess unverified
    folds = fold guessed <> fold unfinished <> fold passed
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
-- a finding, or the title of the fold of any other check. A check that did
-- not pass at a commit the bot guessed did finish, so its fold's title says
-- why it is no finding. The grader's sheet shows them before the line
-- ("Dfreview.Eval.Sheet.Reveal").
checkGroup :: Check -> Text
checkGroup check = case checkStatus check of
  Fail -> findingsTitle <> ", " <> severityWord (checkSeverity check)
  Unverified
    | checkAtGuess check -> "Checks that did not pass at the commit the bot took as delivered"
    | otherwise -> "Checks that could not finish"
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
        <> sentence (plain 400 (checkDetail check))
        <> ruleOf check

-- | The rule a check failed, as a tool rule.
ruleOf :: Check -> Text
ruleOf check = " " <> checkRule check <> ", a tool rule"
