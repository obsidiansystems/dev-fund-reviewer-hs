-- | The header of the bot's comment: what the review is of, whose report
-- it read when a @/verify@ linked its author to the grant, or left unread
-- when its author is not linked to it, what was delivered and why the code
-- of a delivered repository could not be read, the other linked
-- repositories, which were not checked as delivered code, who started it, and
-- the fixed disclaimer with the model and the bot's commit.
module Dfreview.Post.Render.Header (header) where

import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Report (linksOfReport, unlinkedWords)
import Dfreview.Checks.Repos (codeRepos, sameRepo)
import Dfreview.Config (disclaimer)
import Dfreview.Post.Escape (codeOf, plain)
import Dfreview.Post.Input (ReviewData (..), assessmentOf, evidenceReader, reportRead, unjudged)
import Dfreview.Text (code, cut, more, sentenceList, upTo)
import Dfreview.Types.Artifacts (StaticAnalysisArtifact (..), UnreadRepo (..))
import Dfreview.Types.Milestone (IssueRef (..), Spec (..), Target (..), contextDelivery, contextIssue, contextSpec, contextTargets, reportAuthors)
import Dfreview.Types.Run (BotInfo (..), RunInfo (..), triggerWords)
import Dfreview.Types.State (BotState (..))
import Dfreview.Types.Verdict (Assessment (..))
import Dfreview.Types.Writes (StartArtifact (..))

-- | The first lines of the body: the title, a blank line, the meta line,
-- a blank line, then the disclaimer in a quote with the model that served
-- the review and the bot's commit.
header :: ReviewData -> [Text]
header review =
  [ "## Milestone review: " <> plain 160 (issueRefTitle issue)
  , ""
  , meta
  , ""
  , "> " <> disclaimer
  , "> Model: " <> modelLine review <> "." <> commitWords
  , ""
  ]
  where
    meta =
      T.intercalate " · " $
        [issueLine, milestoneLine] <> reportLine review <> [deliveredLine review] <> alsoLinkedLine review <> [startLine review]
    start = reviewStart review
    issue = contextIssue context
    context = checksContext (reviewChecks review)
    issueLine = "Issue " <> T.pack (show (startIssue start))
    spec = contextSpec context
    milestoneLine = maybe "Milestone not read from the title" ("Milestone " <>) (specMilestone spec)
    commitWords = case T.take 12 (botCommit (startBot start)) of
      "" -> ""
      short -> " Bot commit: `" <> short <> "`."

-- | Whose report the review read, when every comment of it is by an
-- account that a listed reviewer or the milestone's champion linked to the
-- grant with @/verify \@login@; or whose report it did not read, when only
-- accounts not linked to the grant posted one. Any other review has no
-- such part.
reportLine :: ReviewData -> [Text]
reportLine review
  | not (null unlinked) = reportBy (unlinkedWords unlinked)
  | not (null authors) && all (`elem` linked) authors =
      reportBy (sentenceList (map code authors) <> ", linked to the grant with `/verify`")
  | otherwise = []
  where
    reportBy accounts = ["Report by " <> accounts]
    checks = reviewChecks review
    unlinked = checksUnlinked checks
    authors = reportAuthors (contextDelivery (checksContext checks))
    linked = map T.toLower (stateLinked (startState (reviewStart review)))

-- | What was delivered: each delivered repository at its commit, in the
-- header's words. A commit the report named by no version of its own is
-- marked as a guess, and where the code checks could not read the code, the
-- reason follows. With no report read, what was delivered is not known.
deliveredLine :: ReviewData -> Text
deliveredLine review = "Delivered: " <> listed
  where
    listed
      | not (null targets) = T.intercalate ", " (map atCommit targets)
      | reportRead review = "no repository was identified"
      | otherwise = "not known"
    checks = reviewChecks review
    targets = contextTargets (checksContext checks)
    atCommit Target{targetRepo = repo, targetSha = sha, targetHow = how, targetGuessed = guessed} =
      codeOf repo
        <> " at `"
        <> T.take 12 sha
        <> "` ("
        <> plain 400 how
        <> (if guessed then ", a guess" else "")
        <> foldMap notRead (find ((== repo) . unreadRepo) (checksUnread checks))
        <> ")"
    notRead unread = "; the code checks could not read its code: " <> plain 200 (unreadWhy unread)

-- | The repositories the report links as code that the review did not check
-- as delivered code: not taken as delivered, past the limit, or with no
-- commit read. At most five are named.
alsoLinkedLine :: ReviewData -> [Text]
alsoLinkedLine review = case [repo | repo <- codeRepos reportLinks, not (any (sameRepo repo . targetRepo) targets)] of
  [] -> []
  repos -> ["Also linked, not checked as delivered code: " <> upTo 5 more (map (codeOf . cut 140) repos)]
  where
    context = checksContext (reviewChecks review)
    targets = contextTargets context
    reportLinks = concatMap linksOfReport (contextDelivery context)

-- | Who started the run, in the comment's words: the starter's login in
-- backticks, or the trigger alone for a run nobody started.
startLine :: ReviewData -> Text
startLine review = case runStarter run of
  Just login -> "Started by " <> code login <> " (" <> triggerWords (runTrigger run) <> ")"
  Nothing -> "Started by the " <> triggerWords (runTrigger run)
  where
    run = startRun (reviewStart review)

-- | The model that served the review. A review without an assessment names
-- the model that looked for the evidence, or none, and says that the AI
-- review did not run or did not finish.
modelLine :: ReviewData -> Text
modelLine review = case assessmentOf review of
  Just assessment -> code (assessmentModel assessment)
  Nothing -> maybe "none" ((<> " for the evidence check") . code) (evidenceReader review) <> ", the AI review " <> unjudged review
