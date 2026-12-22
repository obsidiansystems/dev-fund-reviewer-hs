-- | The header of the bot's comment: what the review is of, whose report
-- it read or left unread when that is not the grantee set's own, what was
-- delivered, who started it, and the fixed disclaimer with the model and
-- the bot's commit.
module Dfreview.Post.Render.Header (header) where

import Data.Containers.ListUtils (nubOrd)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (disclaimer)
import Dfreview.Post.Escape (codeOf, plain)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Text (code, sentenceList)
import Dfreview.Types.Artifacts (AssessArtifact (..), StaticAnalysisArtifact (..))
import Dfreview.Types.Milestone (IssueRef (..), ReportComment (..), Spec (..), Target (..), contextDelivery, contextIssue, contextSpec, contextTargets)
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
    meta = T.intercalate " · " ([issueLine, milestoneLine] <> reportLine review <> [deliveredLine review, startLine review])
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
-- account a listed reviewer linked to the grant, so that the grantee set
-- alone would not have given it; or whose report it did not read, when
-- only accounts not linked to the grant posted one. Any other review has
-- no such part.
reportLine :: ReviewData -> [Text]
reportLine review
  | not (null unlinked) = ["Report by " <> sentenceList (map code unlinked) <> ", not linked to the grant, not read"]
  | not (null authors) && all (`elem` linked) authors =
      ["Report by " <> sentenceList (map code authors) <> ", linked to the grant by a listed reviewer"]
  | otherwise = []
  where
    unlinked = checksUnlinked (reviewChecks review)
    authors = nubOrd (map reportAuthor (contextDelivery (checksContext (reviewChecks review))))
    linked = map T.toLower (stateLinked (startState (reviewStart review)))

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
