-- | MS-CI: the project's own CI at each delivered commit, read from GitHub's
-- check runs. A run that failed fails the check; a commit whose runs were
-- all read and all passed passes. It is the project's CI, not an
-- independent run, and the wording says so.
module Dfreview.Checks.Ci
  ( CheckRun (..)
  , CheckRuns (..)
  , decideCi
  , ciChecks
  ) where

import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Config.Rules (Rules, check)
import Dfreview.GitHub (describeError, ghGet)
import Dfreview.Text (plural, sentenceList)
import Dfreview.Types.Check (Check (..), Status (..))
import Dfreview.Types.Milestone (Context (..), Target (..))

-- | One check run GitHub lists for a commit.
data CheckRun = CheckRun
  { ciRunName :: Text
  -- ^ The run's name, such as @build@.
  , ciRunConclusion :: Maybe Text
  -- ^ Its conclusion, or 'Nothing' while it is still running.
  }
  deriving stock (Eq, Show)

instance FromJSON CheckRun where
  parseJSON = withObject "check run" $ \object -> do
    name <- object .: "name"
    conclusion <- object .:? "conclusion"
    pure (CheckRun{ciRunName = name, ciRunConclusion = conclusion})

-- | The check runs GitHub lists for a commit, at most 100, and how many
-- there are in all.
data CheckRuns = CheckRuns
  { ciRuns :: [CheckRun]
  -- ^ The runs in the first page of GitHub's answer.
  , ciTotal :: Int
  -- ^ How many runs the commit has, those past the first page too.
  }
  deriving stock (Eq, Show)

instance FromJSON CheckRuns where
  parseJSON = withObject "check runs" $ \object ->
    CheckRuns <$> object .: "check_runs" <*> object .: "total_count"

-- | The check of each delivered commit's own CI.
ciChecks :: CheckInput -> IO [Check]
ciChecks input = mapM (oneTarget input) (contextTargets (inputContext input))

oneTarget :: CheckInput -> Target -> IO Check
oneTarget input target = do
  let repo = targetRepo target
      sha = targetSha target
  answer <-
    ghGet
      (inputGitHub input)
      ("repos/" <> repo <> "/commits/" <> sha <> "/check-runs?per_page=100")
  pure $ case answer of
    Left err -> unreadCi (inputRules input) target (describeError err)
    Right runs -> decideCi (inputRules input) target runs

-- | What the check runs at a delivered commit say about the project's CI.
-- Only a run that succeeded is read as passing; a failed, cancelled or timed
-- out run is a finding, and a commit with no completed run is unverified.
-- So is a commit with more runs than GitHub's answer holds, when none in
-- the answer failed: a run that was not read could have failed. The
-- sentence says how many were not read.
decideCi :: Rules -> Target -> CheckRuns -> Check
decideCi rules target runs =
  (check rules "MS-CI" status subject (detail <> "."))
    { checkUrl = Just ("https://github.com/" <> repo <> "/commit/" <> sha)
    }
  where
    repo = targetRepo target
    sha = targetSha target
    short = T.take 12 sha
    subject = repo <> " CI at " <> short
    completed = mapMaybe withConclusion (ciRuns runs)
    failures = [(ciRunName run, conclusion) | (run, conclusion) <- completed, conclusion `notElem` allowed]
    allowed = ["success", "skipped", "neutral"]
    successes = [run | (run, conclusion) <- completed, conclusion == "success"]
    unread = ciTotal runs - length (ciRuns runs)
    status
      | not (null failures) = Fail
      | null successes || unread > 0 = Unverified
      | otherwise = Pass
    detail
      | not (null failures) =
          "The project's own CI at "
            <> short
            <> " has "
            <> T.pack (show (length failures))
            <> " of "
            <> plural (length completed) "check run"
            <> " not passing"
            <> notRead
            <> ": "
            <> sentenceList (take 4 failedNames)
            <> moreNames
      | null completed =
          "the project's own CI at " <> short <> " has no completed check run" <> notRead
      | null successes =
          "The project's own CI at "
            <> short
            <> " has no check run that passed"
            <> notRead
            <> ": "
            <> described completed
      | otherwise =
          "the project's own CI at "
            <> short
            <> " has "
            <> plural (length completed) "completed check run"
            <> notRead
            <> ": "
            <> described completed
    -- each name with its conclusion once, as one name can stand for
    -- several runs; the ones left out are counted as names
    failedNames = [name <> " (" <> conclusion <> ")" | (name, conclusion) <- nubOrd failures]
    moreNames
      | length failedNames > 4 = " and " <> plural (length failedNames - 4) "more name"
      | otherwise = ""
    notRead
      | unread > 0 = " (" <> T.pack (show unread) <> " more not read)"
      | otherwise = ""

withConclusion :: CheckRun -> Maybe (CheckRun, Text)
withConclusion run = case ciRunConclusion run of
  Just conclusion -> Just (run, conclusion)
  Nothing -> Nothing

-- | The completed runs as one sentence names them: the first eight, and
-- how many more.
described :: [(CheckRun, Text)] -> Text
described completed = upTo 8 [ciRunName run <> " (" <> conclusion <> ")" | (run, conclusion) <- completed]

-- | Names as one sentence lists them: the first @n@, and how many more.
upTo :: Int -> [Text] -> Text
upTo n names
  | length names <= n = sentenceList names
  | otherwise = sentenceList (take n names) <> " and " <> T.pack (show (length names - n)) <> " more"

unreadCi :: Rules -> Target -> Text -> Check
unreadCi rules target why =
  (check rules "MS-CI" Unverified (targetRepo target <> " CI at " <> T.take 12 (targetSha target)) ("the check runs could not be read: " <> why))
    { checkUrl = Just ("https://github.com/" <> targetRepo target <> "/commit/" <> targetSha target)
    }
