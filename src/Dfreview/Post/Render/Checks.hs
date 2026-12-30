-- | The @### Findings from the code checks@ section: the checks that did
-- not pass, grouped by severity, each with its finding id; then the other
-- checks in folds of their own, so the findings stay at the top. A fold
-- leaves out a check whose words an ask of the evidence check gives, and says
-- once, over its lines, what those that say that a link opens leave open.
module Dfreview.Post.Render.Checks
  ( findingsSection
  , failedChecks
  , guessedChecks
  , listedChecks
  , notChecked
  , checkGroup
  , checkWords
  , checkSources
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Url (bareUrlPattern, isWeb)
import Dfreview.Markdown (withoutEndMarks)
import Dfreview.Post.Escape (codeOf, oneLine, plain, prose)
import Dfreview.Post.Input (ReviewData (..), reportRead)
import Dfreview.Post.Render.Fold (counted, folded)
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Post.Render.Sources (Source, sourcesEnd)
import Dfreview.Regex (matches)
import Dfreview.Text (cut)
import Dfreview.Types.Artifacts (EvidenceArtifact (..), StaticAnalysisArtifact (..))
import Dfreview.Types.Check (Check (..), Severity (..), Status (..), findingDetail, findingId, foldedDetail, linkOpens)
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), ItemState (..))
import Dfreview.Types.Milestone (contextTargets)

-- | The severity of a finding, as the section names it.
severityWord :: Severity -> Text
severityWord = \case
  Blocker -> "Blocker"
  Major -> "Major"
  Minor -> "Minor"
  Info -> "Note"

-- | The section, as lines. What was not checked ('notChecked') stands before
-- the findings, and with no failed check it stands in place of their count,
-- as a count of 0 would read as a clean result.
findingsSection :: ReviewData -> [Text]
findingsSection review = ["### " <> title, ""] <> maybe [] (\why -> [why, ""]) gap <> failedLines <> folds
  where
    checks = checksChecks (reviewChecks review)
    failed = failedChecks review
    unverified = [c | c <- checks, checkStatus c == Unverified]
    passed = [c | c <- checks, checkStatus c == Pass]
    gap = notChecked review
    counts = counted findingsTitle failed
    (title, failedLines) = case (failed, gap) of
      ([], Just _) -> (findingsTitle, [])
      ([], Nothing) -> (counts, [if null unverified then "No failed checks." else "No findings.", ""])
      _ -> (counts, concatMap group [Blocker, Major, Minor, Info])
    group severity = case [c | c <- failed, checkSeverity c == severity] of
      [] -> []
      group' -> ["**" <> severityWord severity <> "**", ""] <> map line group' <> [""]
    listed = listedChecks (reviewEvidence review)
    undecided = listed (filter (not . checkAtGuess) unverified)
    folds = concatMap fold [guessedChecks review, undecided, listed passed]
    fold [] = []
    fold cs@(c : _) = folded (counted (checkGroup c) cs) (onLinks cs <> map line cs)
    onLinks cs
      | any ((== linkOpens) . checkDetail) cs =
          ["`" <> linkOpens <> "` says only that the address answered: the check did not look at what the page shows.", ""]
      | otherwise = []
    line check = "- `" <> findingId check <> "` " <> checkWords check

-- | The checks that failed, which are the review's findings.
failedChecks :: ReviewData -> [Check]
failedChecks review = [c | c <- checksChecks (reviewChecks review), checkStatus c == Fail]

-- | The listed checks that did not pass at a commit the bot guessed, which
-- are no findings, as another commit may be the delivered one.
guessedChecks :: ReviewData -> [Check]
guessedChecks review =
  listedChecks
    (reviewEvidence review)
    [c | c <- checksChecks (reviewChecks review), checkStatus c == Unverified, checkAtGuess c]

-- | The checks that have a line of their own: every finding, and each other
-- check but one that an ask of the evidence check gives, its subject and what
-- it found, alone or beside others of which it found the same. The grader's
-- sheet shows the same checks ("Dfreview.Eval.Sheet.Reveal").
listedChecks :: Maybe EvidenceArtifact -> [Check] -> [Check]
listedChecks evidence = filter (\c -> checkStatus c == Fail || not (any (givesCheck c) asks))
  where
    asks =
      [ why
      | Just found <- [evidence]
      , item <- completenessItems (evidenceCompleteness found)
      , checkedState item == Missing || checkedState item == CantVerify
      , Just why <- [checkedWhy item]
      ]
    givesCheck c ask = withoutEndMarks (checkDetail c) `T.isInfixOf` ask && namesSubject c ask
    -- the subject is a word of its own, as the address of one pull request
    -- can start that of another; that of MS-FILES only counts the paths
    namesSubject c ask = checkRule c == "MS-FILES" || checkSubject c `elem` map withoutEndMarks (T.words ask)

-- | What the code checks did not look at, and why: the delivery when no report
-- was read, and what a repository holds when none was read.
notChecked :: ReviewData -> Maybe Text
notChecked review
  | not (reportRead review) = Just "The delivery was not checked, because no delivery report was read."
  | null (contextTargets (checksContext (reviewChecks review))) =
      Just $
        "The files, license, CI and settings were not checked, because no delivered repository was read."
          <> " They are checked when the report links the delivered repository and the bot can read it."
  | otherwise = Nothing

-- | The section's title, before its count of findings.
findingsTitle :: Text
findingsTitle = "Findings from the code checks"

-- | The group a check's line stands in, in the words of the headings that
-- name it, without their counts: the section's title and the severity of
-- a finding, or the title of the fold of any other check. A check that did
-- not pass at a commit the bot guessed has a fold of its own, whose title
-- says why it is no finding. The grader's sheet shows them before the line
-- ("Dfreview.Eval.Sheet.Reveal").
checkGroup :: Check -> Text
checkGroup check = case checkStatus check of
  Fail -> findingsTitle <> ", " <> severityWord (checkSeverity check)
  Unverified
    | checkAtGuess check -> "Checks that did not pass at the commit the bot took as delivered"
    | otherwise -> "Checks that neither passed nor failed"
  Pass -> "Passed checks"

-- | A check's words after its id, as its line shows them: a finding's
-- detail, its source and the rule it failed; in a fold, the check's subject,
-- its detail, its source and its rule. A finding on an address, such as a
-- link or a CI run, or by one of the 'repositoryRules' shows its subject too,
-- since its detail does not name it. An address is shown as code, whole up to
-- 300 characters, so that a reader can copy it. The grader's sheet shows a
-- check in these words ("Dfreview.Eval.Sheet.Reveal").
checkWords :: Check -> Text
checkWords check
  | checkStatus check == Fail =
      (if showsSubject then subject else "")
        <> sentence (plain findingDetail (checkDetail check))
        <> ending
  | otherwise =
      subject
        <> sentence (shown foldedDetail (checkDetail check))
        <> ending
  where
    ending = sourcesEnd (checkSources check) <> ruleOf check
    onAddress = isAddress check
    showsSubject = onAddress || checkRule check `elem` repositoryRules
    subject = "**" <> named (checkSubject check) <> ".** "
    named
      | onAddress = codeOf . cut 300 . oneLine
      | otherwise = plain 140
    -- In a fold MS-DELIVERY's detail is the bot's own words and the logins
    -- GitHub gave, so an account in backquotes is code, as in the header. The
    -- detail of any other rule can hold a submission's words.
    shown
      | checkRule check == "MS-DELIVERY" = prose
      | otherwise = plain

-- | Where a reader can see what a check found, under the check's subject: a
-- page on GitHub or on a package registry, whose address the bot or GitHub
-- wrote. A check on an address has no source here, since that address may be
-- anyone's, nor has one on a link that the report writes without its scheme.
checkSources :: Check -> [Source]
checkSources check = [(checkSubject check, Just url) | not (isAddress check), Just url <- [checkUrl check], isWeb url]

-- | Whether a check is about an address, such as a link of the report, also
-- one that has a word before its address.
isAddress :: Check -> Bool
isAddress = matches bareUrlPattern . checkSubject

-- | The rules whose findings name the delivered repository in their subject
-- alone: its own CI, and the settings its README and its tests name. One on
-- the settings the delivery report names starts with @Delivery report@, as
-- its pass does in a fold.
repositoryRules :: [Text]
repositoryRules = ["MS-CI", "MS-NAMES"]

-- | The rule a check failed, as a tool rule.
ruleOf :: Check -> Text
ruleOf check = " " <> checkRule check <> ", a tool rule"
