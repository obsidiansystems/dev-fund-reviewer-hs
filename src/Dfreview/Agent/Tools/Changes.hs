-- | The tool that lists what changed in a delivered repository from one
-- version to another, by GitHub's own comparison of the two. Some criteria
-- ask to add to something or to improve it, and the delivered code alone does
-- not show whether that happened.
module Dfreview.Agent.Tools.Changes (listChangesTool) where

import Control.Applicative ((<|>))
import Control.Monad (mfilter)
import Data.Aeson (FromJSON (..), Value)
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Dfreview.Agent.Pass (Tool)
import Dfreview.Agent.State (AgentState (..))
import Dfreview.Agent.Tools.Answers (changesAnswer, unreadRepository)
import Dfreview.Agent.Tools.Common (textField, toolOf)
import Dfreview.Agent.Wire (failure)
import Dfreview.GitHub (comparisonPath)
import Dfreview.Http (escapedPath)
import Dfreview.Page.Pull (Commit (..))
import Dfreview.Types.Milestone (Target (..), contextMergeDay)
import Dfreview.Verify.Claims.Common (targetOf)
import Dfreview.Verify.Sources (Facts (..), Sources (..))

-- | The files and the commits that differ between two versions of a delivered
-- repository.
listChangesTool :: Tool AgentState
listChangesTool =
  toolOf
    "list_changes"
    "What changed in a delivered repository from one version to another, by GitHub's own comparison: the files, each with how many lines it gained and lost, and the commits, the oldest first. GitHub lists at most 300 files and the newest 250 commits: file_count says how many files are listed, and commit_count how many commits there are. Give from and to as a tag, a commit or a day such as 2026-05-01, the older version as from: the other way round the list is empty. A day stands for the last commit dated before it. The committer sets that date, so the list shows where to look and is no proof of when something was made. An empty from is the day on which the proposal was merged, and an empty to is the delivered commit. A URL_TEXT claim on the url of the answer can quote a line of the list."
    ["repo", "from", "to"]
    False
    ( \state input -> do
        let facts = agentFacts state
            sources = agentSources state
            repo = textField input "repo"
            given field = mfilter (not . T.null) (Just (textField input field))
        (,) state <$> case (targetOf facts repo, given "from" <|> contextMergeDay (factsContext facts)) of
          (Nothing, _) -> pure (unreadRepository repo)
          (_, Nothing) -> pure (failure "the day on which the proposal was merged is not known: give from")
          (Just target, Just from) -> do
            versions <- traverse (versionOf sources target) [from, fromMaybe (targetSha target) (given "to")]
            either (pure . failure) (changesBetween sources target . T.intercalate "...") (sequence versions)
    )

-- | What changed between two versions of a repository, named as in the
-- address of their comparison: @v1.0.0...v1.1.0@.
changesBetween :: Sources -> Target -> Text -> IO Value
changesBetween sources target versions =
  changesAnswer url <$> readGitHub sources ("the comparison " <> url) (comparisonPath repo versions)
  where
    repo = targetRepo target
    url = "https://github.com/" <> repo <> "/compare/" <> versions

-- | A version as the address of a comparison names it: a tag or a commit by
-- its own name, and a day by the last commit dated before it in the history of
-- the delivered commit.
--
-- The committer sets that date, and the commit can be one of a branch that was
-- merged later, so a list from a day can hold too much or too little. That is
-- good enough here: the list only shows the model where to look, and a claim
-- on its page is the team's word, which supports no Met alone.
versionOf :: Sources -> Target -> Text -> IO (Either Text Text)
versionOf sources target version
  -- git allows no such name, and it could step up the path
  | ".." `T.isInfixOf` version = pure (Left ("no version is named " <> version <> ": give one tag, commit or day"))
  | isNothing (iso8601ParseM (T.unpack version) :: Maybe Day) = pure (Right (escapedPath version))
  | otherwise = do
      commits <- readGitHub sources ("the commits of " <> repo <> " before " <> version) lastBefore
      pure $ case commits of
        Right (commit : _) -> Right (commitSha commit)
        Right [] -> Left (repo <> " has no commit dated before " <> version)
        Left why -> Left why
  where
    repo = targetRepo target
    lastBefore = "repos/" <> repo <> "/commits?sha=" <> targetSha target <> "&until=" <> version <> "T00:00:00Z&per_page=1"

-- | What GitHub's API answers to a path, or why the thing that the path
-- stands for could not be read.
readGitHub :: FromJSON a => Sources -> Text -> Text -> IO (Either Text a)
readGitHub sources what path = do
  answer <- sourceGitHub sources path
  pure (first ((what <> " could not be read: ") <>) (answer >>= first T.pack . parseEither parseJSON))
