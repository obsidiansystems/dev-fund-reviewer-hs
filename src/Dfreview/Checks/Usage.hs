-- | MS-CLAIM: sentences of the delivery report that put a number to usage.
-- Usage is listed for a person to judge; the bot never assesses it, so each
-- sentence becomes an unverified check that quotes it.
module Dfreview.Checks.Usage (usageSentences, sentencesCounting, CountPatterns, countOf, splitSentences, usageChecks) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..), atLine)
import Dfreview.Checks.Url (bareUrlPattern)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Markdown (Seen (..), ownText, seen, visible, withoutEndMarks)
import Dfreview.Regex (Regex, matches, regex, regexI, regexSource, replaceAll)
import Dfreview.Text (cut)
import Dfreview.Types.Check (Check, Status (..))
import Dfreview.Types.Milestone (Context (..), ReportComment (..))

-- | The sentences of a text with a count of usage in them: a number within
-- two words of users, transactions, validators, wallets, teams and the
-- like, or after such a word in a label or a table's cell, however short
-- that is, or how many times something was downloaded, installed, pulled or
-- cloned. Dates, versions, CIP numbers, test counts, amounts of CC and the
-- projects of a workspace are removed first, because a number beside those
-- words is not a usage claim. Text a reader does not see is left out.
usageSentences :: Text -> [(Int, Text)]
usageSentences text =
  [ (number, sentence)
  | (number, line) <- zip [1 ..] (T.splitOn "\n" (visible text))
  , sentence <- sentencesCounting usageCounts line
  ]

-- | The sentences of a line that hold a count, once the numbers that
-- 'usageSentences' leaves out are removed. Only one with a label may have
-- fewer than 20 characters.
sentencesCounting :: CountPatterns -> Text -> [Text]
sentencesCounting patterns line =
  [ sentence
  | sentence <- splitSentences line
  , let counts = clean sentence
  , matches (countAfter patterns) counts || (T.length sentence >= 20 && matches (countBefore patterns) counts)
  ]

-- | The sentences of a text. The end of a line ends one too.
splitSentences :: Text -> [Text]
splitSentences text = filter (not . T.null) (map T.strip (T.splitOn "\n" (replaceAll sentenceEnd "\n" text)))

sentenceEnd :: Regex
sentenceEnd = regex "(?<=[.!?])\\s+"

clean :: Text -> Text
clean =
  replaceAll bareUrlPattern " "
    . replaceAll testCount " "
    . replaceAll datePattern " "
    . replaceAll moneyPattern " "
    . replaceAll versionPattern " "
    . replaceAll milestonePattern " "
    . replaceAll ratePattern " "
    . replaceAll cipPattern " "
    . replaceAll workspacePattern " "

testCount :: Regex
testCount = regexI "\\b\\d[\\d,.]*\\s+(?:[A-Za-z-]+\\s+){0,3}(?:tests?|specs?|test cases|assertions?)\\b"

datePattern :: Regex
datePattern =
  regexI "\\b(?:jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec)[a-z]*\\.?\\s+\\d{1,2}\\b|\\b\\d{4}-\\d{2}-\\d{2}\\b"

moneyPattern :: Regex
moneyPattern = regexI "\\b\\d[\\d,.]*\\s*(?:cc|canton coins?|usd|\\$)\\b"

versionPattern :: Regex
versionPattern = regexI "\\bv?\\d+\\.\\d+\\.\\d+[\\w.+-]*\\b"

milestonePattern :: Regex
milestonePattern = regexI "\\b(?:month|week|day|milestone|phase|step|part|item|section|version)\\s*\\d+\\b"

ratePattern :: Regex
ratePattern = regexI "\\b\\d[\\d,.]*\\s+\\w+\\s+(?:per|\\/)\\s*(?:second|minute|min|hour|s)\\b"

-- | A CIP's number, as in CIP-0103: "CIP-0103 wallets" counts no wallets.
cipPattern :: Regex
cipPattern = regexI "\\bCIP[- ]?\\d+"

-- | The projects of a workspace, also with their count before them, as in
-- "3 workspace projects", which a package manager prints.
workspacePattern :: Regex
workspacePattern = regexI "\\b(?:\\d[\\d,.]*\\s+(?:[A-Za-z-]+\\s+)?)?workspace projects\\b"

-- | The two ways to write a count.
data CountPatterns = CountPatterns
  { countBefore :: Regex
  -- ^ A number, at most two words, and what is counted, and in 'usageCounts'
  -- also how many times something was downloaded. Teams, projects, partners
  -- and integrations are counted only in the plural, since a year may stand
  -- before one, as in "a 2025 project".
  , countAfter :: Regex
  -- ^ A count after its label: at the head of a sentence what is counted,
  -- as a label or a table's cell, and its number after it, as in
  -- "Registered users: 20,000" or "User count: 20,000". A singular
  -- describes another word, as in "Contract coverage: 92%", and is no such
  -- label.
  }

-- | The patterns for a count of some nouns, which are given as the
-- alternatives of a pattern.
countOf :: Text -> CountPatterns
countOf nouns =
  CountPatterns
    { countBefore =
        regexI
          ( "\\b"
              <> countNumber
              <> "\\s+(?:[A-Za-z-]+\\s+){0,2}(?!(?:team|project|partner|integration)\\b)"
              <> counted
          )
    , countAfter =
        regexI
          ( "^(?:\\W|\\d+[.)])*+(?:[A-Za-z-]+\\s+){0,2}"
              <> counted
              <> "(?:(?<=s|tvl|volume|traffic)|\\s+count\\b)[^:|]{0,40}(?::(?!:)|\\|)\\W*"
              <> countNumber
              <> "(?!\\w)"
          )
    }
  where
    counted = "(?:" <> nouns <> ")\\b"

-- | The number of a count, as in "20,000", "1.2k+" or "3 million". Its
-- figures end in a digit: the comma in "from 1 to 2, both wallets" ends a
-- clause.
countNumber :: Text
countNumber = "\\d(?:[\\d,.]*\\d)?(?:\\s*(?:k|m|million|thousand)\\+?|\\+)?"

-- | A count of usage, also as in "downloaded more than 20,000 times".
usageCounts :: CountPatterns
usageCounts = nouns{countBefore = regexI (regexSource (countBefore nouns) <> "|" <> timesTaken)}
  where
    nouns =
      countOf
        ( "users?|transactions?|validators?|wallets?|downloads?|installs?|dapps?|teams?|projects?|partners?"
            <> "|integrations?|tvl|contracts?|payments?|customers?|transfers?|volume|traffic"
        )
    timesTaken = "\\b(?:downloaded|installed|pulled|cloned)\\s+(?:[A-Za-z-]+\\s+){0,2}" <> countNumber <> "\\s+times\\b"

-- | Up to ten usage claims of the delivery, each an unverified check with the
-- address of the comment that makes it.
usageChecks :: CheckInput -> [Check]
usageChecks input =
  take
    10
    [ one (inputRules input) comment claim
    | comment <- contextDelivery (inputContext input)
    , claim <- usageSentences (ownText (reportBody comment))
    ]

one :: Rules -> ReportComment -> (Int, Text) -> Check
one rules comment (number, sentence) =
  atLine comment number $
    check
      rules
      "MS-CLAIM"
      Unverified
      ("Claim on line " <> T.pack (show number) <> " of the delivery report")
      ("The report states \"" <> cut 200 (withoutEndMarks (seenText (seen sentence))) <> "\". It is listed for a person to check; usage is not assessed.")
