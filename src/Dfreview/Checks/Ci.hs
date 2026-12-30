-- | MS-CI: the project's own CI at each delivered commit, read from GitHub's
-- check runs. A run that failed fails the check; a commit whose runs were
-- all read and all passed passes. A run of Dependabot decides nothing, since
-- it does not test the delivered code. It is the project's CI, not an
-- independent run, and the wording says so.
module Dfreview.Checks.Ci
  ( CheckRun (..)
  , CheckRuns (..)
  , decideCi
  , ciChecks
  ) where

import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.List (partition)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..), failedDetail)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.GitHub (describeError, ghGetUntil)
import Dfreview.Text (firstWithin, more, plural, upTo)
import Dfreview.Types.Check (Check (..), Status (..), foldedDetail)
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

-- | The check runs GitHub lists for a commit, those that were read, and how
-- many there are in all.
data CheckRuns = CheckRuns
  { ciRuns :: [CheckRun]
  -- ^ The runs in the pages of GitHub's answer that were read.
  , ciTotal :: Int
  -- ^ How many runs the commit has, those past these pages too.
  }
  deriving stock (Eq, Show)

-- | The runs of two pages of one answer. Each page gives the number of all.
instance Semigroup CheckRuns where
  a <> b = CheckRuns{ciRuns = ciRuns a <> ciRuns b, ciTotal = max (ciTotal a) (ciTotal b)}

instance Monoid CheckRuns where
  mempty = CheckRuns{ciRuns = [], ciTotal = 0}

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
    ghGetUntil
      (inputGitHub input)
      runPages
      (const False)
      ("repos/" <> repo <> "/commits/" <> sha <> "/check-runs?per_page=100")
  pure $ case answer of
    Left err -> unreadCi (inputRules input) target (describeError err)
    Right runs -> decideCi (inputRules input) target runs

-- | The most pages of a commit's check runs that are read, of 100 runs each.
runPages :: Int
runPages = 10

-- | What the check runs at a delivered commit say about the project's CI.
-- Only a run that succeeded is read as passing; a failed, cancelled or timed
-- out run is a finding, and a commit with no completed run is unverified.
-- So is a commit with more runs than were read, when none of those read
-- failed: a run that was not read could have failed. The sentence says how
-- many were not read. It counts checks by name, one as not passing when any
-- of its runs did not pass, since a nightly job has a run for each night, and
-- names those that did not fail too: eight at most, and only as many as the
-- comment has room for. The runs of Dependabot are named apart, after what
-- the others decide.
decideCi :: Rules -> Target -> CheckRuns -> Check
decideCi rules target CheckRuns{ciRuns = runs, ciTotal = total} =
  (check rules "MS-CI" status subject (detail <> "." <> apart))
    { checkUrl = Just ("https://github.com/" <> repo <> "/commit/" <> sha)
    }
  where
    repo = targetRepo target
    sha = targetSha target
    short = T.take 12 sha
    subject = repo <> " CI at " <> short
    projectCi = "project's own CI at " <> short
    (updates, completed) = partition (isUpdate . fst) (mapMaybe withConclusion runs)
    apart = foldMap notCounted (checksOf updates)
    checks = checksOf completed
    completedChecks = plural (length checks) "completed check"
    failures = filter ((`notElem` allowed) . snd) completed
    allowed = ["success", "skipped", "neutral"]
    successes = [run | (run, conclusion) <- completed, conclusion == "success"]
    unread = total - length runs
    (status, detail)
      | not (null failures) =
          (Fail, naming (failedDetail target) notPassing ". These did not fail: " (map runText others))
      | total == 0 = (Unverified, "GitHub lists no check run at " <> short)
      | null completed =
          (Unverified, "the " <> projectCi <> " has no completed check run" <> notRead)
      | null successes =
          (Unverified, inFold ("The " <> projectCi <> " has no check run that passed") (map runText checks))
      | otherwise =
          (whenPassed, inFold ("the " <> projectCi <> " has " <> completedChecks <> allPassed) (map named checks))
    -- a success that all the checks share is said once, before their names
    (allPassed, named)
      | length checks > 1, length successes == length completed = (", all with success", nameOf)
      | otherwise = ("", runText)
    inFold start = naming foldedDetail (start <> notRead) ": "
    -- a line and as many names as it has room for, where the comment shows
    -- this many characters and a verdict's source adds the subject to them
    naming shown line lead names =
      firstWithin
        (shown - T.length (apart <> " (" <> subject <> ")"))
        [line <> lead <> upTo n more names | not (null names), n <- mostNamed]
        line
    failedNames = upTo 4 more (map runText failedChecks)
    failedChecks = checksOf failures
    others = filter ((`notElem` map nameOf failedChecks) . nameOf) checks
    nameOf = ciRunName . fst
    -- the words on the checks that failed, without the full stop that ends them
    notPassing =
      "The "
        <> projectCi
        <> " has "
        <> T.pack (show (length failedChecks))
        <> " of "
        <> completedChecks
        <> " not passing"
        <> notRead
        <> ": "
        <> failedNames
    -- a run that was not read could have failed
    (whenPassed, notRead)
      | unread > 0 = (Unverified, " (" <> plural unread "more run" <> " not read)")
      | otherwise = (Pass, "")

-- | How many checks the line may name, the most first.
mostNamed :: [Int]
mostNamed = [8, 7 .. 1]

withConclusion :: CheckRun -> Maybe (CheckRun, Text)
withConclusion run = case ciRunConclusion run of
  Just conclusion -> Just (run, conclusion)
  Nothing -> Nothing

-- | Whether a run is one of Dependabot, which GitHub runs to update a
-- project's dependencies.
isUpdate :: CheckRun -> Bool
isUpdate = (== "Dependabot") . ciRunName

-- | The sentence on a check that decides nothing, with a space before it.
notCounted :: (CheckRun, Text) -> Text
notCounted run = " " <> runText run <> " is not counted, since it updates dependencies and does not test the delivered code."

-- | A check as a sentence names it, as @build (failure)@.
runText :: (CheckRun, Text) -> Text
runText (run, conclusion) = ciRunName run <> " (" <> conclusion <> ")"

-- | The checks these runs are of, each once: the first run of each name, with
-- every way the runs of that name ended.
checksOf :: [(CheckRun, Text)] -> [(CheckRun, Text)]
checksOf runs = [(run, waysOf (ciRunName run)) | run <- nubOrdOn ciRunName (map fst runs)]
  where
    waysOf name = T.intercalate ", " (nubOrd [conclusion | (run, conclusion) <- runs, ciRunName run == name])

unreadCi :: Rules -> Target -> Text -> Check
unreadCi rules target why =
  (check rules "MS-CI" Unverified (targetRepo target <> " CI at " <> T.take 12 (targetSha target)) ("the check runs could not be read: " <> why))
    { checkUrl = Just ("https://github.com/" <> targetRepo target <> "/commit/" <> targetSha target)
    }
