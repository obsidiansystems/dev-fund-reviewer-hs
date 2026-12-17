-- | The header of the bot's comment: what the review is of, what was
-- delivered and which linked code was not read, who started it, and the
-- fixed disclaimer with the model and the bot's commit.
module Dfreview.Post.Render.Header (header) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Repos (codeRepos)
import Dfreview.Config (disclaimer)
import Dfreview.Markdown (linkUrl, links, ownText)
import Dfreview.Post.Escape (codeOf, plain)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Text (code, cut, sentenceList)
import Dfreview.Types.Artifacts (AssessArtifact (..), StaticAnalysisArtifact (..))
import Dfreview.Types.Milestone (IssueRef (..), ReportComment (..), Spec (..), Target (..), contextDelivery, contextIssue, contextSpec, contextTargets)
import Dfreview.Types.Run (BotInfo (..), RunInfo (..), triggerWords)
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
    meta = T.intercalate " · " (issueLine : milestoneLine : deliveredLine review : notReadLine review <> [startLine review])
    start = reviewStart review
    issue = contextIssue context
    context = checksContext (reviewChecks review)
    issueLine = "Issue " <> T.pack (show (startIssue start))
    spec = contextSpec context
    milestoneLine = maybe "Milestone not read from the title" ("Milestone " <>) (specMilestone spec)
    commitWords = case T.take 12 (botCommit (startBot start)) of
      "" -> ""
      short -> " Bot commit: `" <> short <> "`."

-- | What was delivered: each delivered repository at its commit, in the
-- header's words. A commit the report named by no version of its own is
-- marked as a guess.
deliveredLine :: ReviewData -> Text
deliveredLine review = "Delivered: " <> listed
  where
    listed
      | null targets = "no repository was identified"
      | otherwise = T.intercalate ", " (map atCommit targets)
    targets = contextTargets (checksContext (reviewChecks review))
    atCommit target =
      codeOf (targetRepo target)
        <> " at `"
        <> T.take 12 (targetSha target)
        <> "` ("
        <> plain 400 (targetHow target)
        <> (if targetGuessed target then ", a guess" else "")
        <> ")"

-- | The repositories the report links as code whose code the review did
-- not read: not taken as delivered, past the limit, or with no commit read.
-- At most five are named.
notReadLine :: ReviewData -> [Text]
notReadLine review = case [repo | repo <- codeRepos reportLinks, T.toLower repo `notElem` map (T.toLower . targetRepo) targets] of
  [] -> []
  repos -> ["Linked as code but not read: " <> sentenceList (map (codeOf . cut 140) (take 5 repos) <> [T.pack (show (length repos - 5)) <> " more" | length repos > 5])]
  where
    context = checksContext (reviewChecks review)
    targets = contextTargets context
    reportLinks = [linkUrl link | comment <- contextDelivery context, link <- links (ownText (reportBody comment))]

-- | Who started the run, in the comment's words: the starter's login in
-- backticks, or the trigger alone for a run nobody started.
startLine :: ReviewData -> Text
startLine review = case runStarter run of
  Just login -> "Started by " <> code login <> " (" <> triggerWords (runTrigger run) <> ")"
  Nothing -> "Started by the " <> triggerWords (runTrigger run)
  where
    run = startRun (reviewStart review)

-- | The model that served the review, or that none did.
modelLine :: ReviewData -> Text
modelLine review = case reviewAssess review >>= assessAssessment of
  Just assessment -> "`" <> assessmentModel assessment <> "`"
  Nothing -> "none, the AI review did not run"
