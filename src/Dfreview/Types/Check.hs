-- | A 'Check' is one thing code looked at, with what it found. Everything
-- the bot states without a model is a 'Check', so a review can always say
-- what was checked and what was not.
module Dfreview.Types.Check
  ( Status (..)
  , statusWords
  , Severity (..)
  , CheckCode (..)
  , TestCounts (..)
  , countedTests
  , testWords
  , Check (..)
  , RuleId
  , findingId
  , checkWithId
  , foldedDetail
  , findingDetail
  , linkOpens
  , reportNames
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Json (enumOptions, recordOptions, sha1Hex)
import GHC.Generics (Generic)

-- | 'Unverified' means the check neither passed nor failed: it could not be
-- completed, or it leaves what it found to a person. It is never a finding
-- against the delivery.
data Status = Pass | Fail | Unverified
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Status where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON Status where parseJSON = genericParseJSON (enumOptions "" '-')

-- | How a run or a check ended, in the comment's words. A run's line and
-- the summary of a claim on a run or a check all use these words.
statusWords :: Status -> Text
statusWords = \case
  Pass -> "passed"
  Fail -> "failed"
  Unverified -> "could not be verified"

data Severity = Blocker | Major | Minor | Info
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Severity where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON Severity where parseJSON = genericParseJSON (enumOptions "" '-')

-- | What code reads of a check beside its status, such as why it has that
-- status.
data CheckCode
  = -- | The cited thing does not exist: a dead link, a missing file, version or tag.
    Absent
  | -- | GitHub answers a private repository as a missing one.
    MaybePrivate
  | -- | The link asks for a sign-in, or did not open without one.
    SignIn
  | -- | Left unopened past the review's caps.
    NotChecked
  | -- | The only time known for it is one the committer set.
    NoServerTime
  | -- | The cited pull request was closed without being merged.
    ClosedUnmerged
  | -- | The cited pull request was merged only after the day of the report.
    MergedAfterReport
  | -- | The cited folder link leads to the repository itself: its ref takes the whole path.
    WholeRepository
  | -- | The delivered tests need a name that neither the README nor the report gives.
    Undocumented
  | -- | The code checks found in the report no tag, release or commit that the
    -- repository had.
    Unnamed
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON CheckCode where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON CheckCode where parseJSON = genericParseJSON (enumOptions "" '-')

-- | What a test runner reported. 'testsPrintedSkip' counts tests that passed
-- but printed that they skipped their work, such as a test that returns
-- early when no node is reachable.
data TestCounts = TestCounts
  { testsPassed :: Int
  , testsFailed :: Int
  , testsSkipped :: Int
  , testsPrintedSkip :: Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON TestCounts where toJSON = genericToJSON (recordOptions "tests")
instance FromJSON TestCounts where parseJSON = genericParseJSON (recordOptions "tests")

-- | Tests that ran their work and passed.
countedTests :: TestCounts -> Int
countedTests counts = testsPassed counts - testsPrintedSkip counts

-- | What a test runner counted, in the comment's words: each count that is
-- not zero. Tests that only printed that they skipped their work passed
-- too; they come last, on top of those counted as passed. A run's line, the
-- summary of its @RUN_RESULT@ claim and the messages to the model use these
-- words.
testWords :: TestCounts -> Text
testWords tests
  | null parts = "no tests"
  | otherwise = T.intercalate ", " parts
  where
    parts = counted <> [printed | testsPrintedSkip tests > 0]
    counted =
      [ T.pack (show n) <> " " <> word
      | (n, word) <- [(countedTests tests, "passed"), (testsFailed tests, "failed"), (testsSkipped tests, "skipped")]
      , n > 0
      ]
    printed = (if null counted then shown <> " passed" else "and " <> shown <> " more passed") <> " but only printed that they skipped their work"
    shown = T.pack (show (testsPrintedSkip tests))

-- | The id of a rule in @criteria/dev-fund.json@, such as @MS-FILES@.
type RuleId = Text

data Check = Check
  { checkRule :: RuleId
  , checkStatus :: Status
  , checkSubject :: Text
  -- ^ What was looked at: a URL, a path, a repository at a commit.
  , checkDetail :: Text
  -- ^ One plain sentence: what was found.
  , checkSeverity :: Severity
  , checkUrl :: Maybe Text
  -- ^ Where a reader can see it.
  , checkLine :: Maybe Int
  -- ^ The line of the delivery report the check is about.
  , checkCode :: Maybe CheckCode
  , checkAtGuess :: Bool
  -- ^ The check ran at a commit the bot took as delivered because no
  -- version the report names fixes the code. A failure there says nothing
  -- sure of the delivery.
  , checkTests :: Maybe TestCounts
  -- ^ For MS-RUN: what the test runner counted.
  , checkPackage :: Maybe Text
  -- ^ For MS-VERSION: the package whose version was looked up.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Check where toJSON = genericToJSON (recordOptions "check")
instance FromJSON Check where parseJSON = genericParseJSON (recordOptions "check")

-- | The six hex characters that name a check in the posted comment, which a
-- @CODE_CHECK@ claim cites and a @/wrong@ mark names. It depends only on
-- what the check is about, so it is the same on every run.
findingId :: Check -> Text
findingId c =
  T.take 6 . sha1Hex . TE.encodeUtf8 $
    T.intercalate "|" [checkRule c, checkSubject c, maybe "" (T.pack . show) (checkLine c)]

-- | The check that a 'findingId' names, if it is among these.
checkWithId :: [Check] -> Text -> Maybe Check
checkWithId checks ident = find ((== ident) . findingId) checks

-- | The most characters of a check's detail that a fold of the posted
-- comment shows: it cuts a longer detail there.
foldedDetail :: Int
foldedDetail = 400

-- | The most characters of a check's detail that a finding's line of the
-- posted comment shows: it cuts a longer detail there.
findingDetail :: Int
findingDetail = 900

-- | The detail of a link's check when the address answered and the check
-- looked at nothing more.
linkOpens :: Text
linkOpens = "link opens"

-- | A sentence of a check's detail that says what the delivery report
-- names, given the words after its start.
reportNames :: Text -> Text
reportNames rest = "The delivery report names " <> rest
