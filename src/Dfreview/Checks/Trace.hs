-- | Reading a posted test log: the commit it says it built, and the tests it
-- says passed. Also recognising a link to a GitHub Actions run. This is a
-- parser, so it is pure and sits apart from the checks that look the names
-- up in the delivered code.
module Dfreview.Checks.Trace
  ( looksLikeTestLog
  , logCommits
  , logTests
  , testIdent
  , definedBy
  , testSource
  , ciRunOf
  , ciRunPath
  ) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (isSuffixOf)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, allCaptures, filledGroups, matches, regex)
import Text.Read (readMaybe)

-- | The repository (@owner/name@) and run number of a link to a GitHub
-- Actions run, or to one of its jobs.
ciRunOf :: Text -> Maybe (Text, Int)
ciRunOf url = case allCaptures ciRunUrl url of
  ([repo, digits] : _) -> (,) repo <$> readMaybe (T.unpack digits)
  _ -> Nothing

ciRunUrl :: Regex
ciRunUrl = regex "^https://github\\.com/([A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+)/actions/runs/([0-9]{1,18})(?:[/?#]|$)"

-- | The path of GitHub's API for a run, by its repository and number.
ciRunPath :: Text -> Int -> Text
ciRunPath repo number = "repos/" <> repo <> "/actions/runs/" <> T.pack (show number)

-- | The commit hashes a log names after @commit@, @HEAD is now at@ or
-- @checkout@. Where GitHub checks out a pull request as merged, as in
-- @HEAD is now at 3f2a1b0 Merge 9c8d7e6f into 1a2b3c4d@, the merged one.
logCommits :: Text -> [Text]
logCommits text = nubOrd (map T.toLower (filledGroups commitLine text))

commitLine :: Regex
commitLine =
  regex
    ( "(?m)(?:\\bcommit\\s+([0-9a-f]{7,40})\\b"
        <> "|HEAD is now at\\s+[0-9a-f]{7,40} Merge ([0-9a-f]{7,40}) into "
        <> "|HEAD is now at\\s+([0-9a-f]{7,40})\\b"
        <> "|\\bcheckout\\s+(?:-b\\s+\\S+\\s+)?([0-9a-f]{7,40})\\b)"
    )

-- | The names of the tests a log says passed, in the forms cargo, Go and
-- pytest print them. Other runners' check-mark lines are not read.
logTests :: Text -> [Text]
logTests text = nubOrd (filledGroups testLine text)

testLine :: Regex
testLine =
  regex
    "(?m)(?:^test\\s+(\\S+)\\s+\\.\\.\\.\\s+ok|^--- PASS:\\s+(\\S+)|^(\\S+\\.py::\\S+)\\s+PASSED)"

-- | Whether a block reads as test output at all.
looksLikeTestLog :: Text -> Bool
looksLikeTestLog text =
  matches testLine text || matches summaryLine text

summaryLine :: Regex
summaryLine = regex "(?m)(test result:|--- PASS:|\\bPASSED\\b|\\bpassed\\b.*\\bin [0-9.]+s)"

-- | The name a search for a test should look for: the last part of a path or
-- class name, without pytest's parameters.
testIdent :: Text -> Text
testIdent = snd . T.breakOnEnd "::" . T.takeWhile (/= '[')

-- | What the code that defines a test holds, as whole words: the test's own
-- name or, for a generated Rust case such as @tests::add::case_1@, the
-- function that the case comes from.
definedBy :: Text -> [Text]
definedBy name = testIdent name : map ("fn " <>) (filledGroups generatedCase name)

-- | The name of a generated case, right after its function's.
generatedCase :: Regex
generatedCase = regex "(\\w+)::case_[0-9]+(?:_\\w+)?$"

-- | Whether a file can define a test 'logTests' reads: any Rust or Python
-- file, and a Go file named as a test, the only one that Go takes tests from.
testSource :: FilePath -> Bool
testSource path = any (`isSuffixOf` path) [".rs", "_test.go", ".py"]
