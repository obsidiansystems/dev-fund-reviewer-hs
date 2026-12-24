-- | MS-CLAIM: sentences of the delivery report that put a number to usage.
-- Usage is listed for a person to judge; the bot never assesses it, so each
-- sentence becomes an unverified check that quotes it.
module Dfreview.Checks.Usage (usageSentences, splitSentences, usageChecks) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.Url (bareUrlPattern)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Markdown (ownText, visible)
import Dfreview.Regex (Regex, matches, regex, regexI, replaceAll)
import Dfreview.Text (cut)
import Dfreview.Types.Check (Check (..), Status (..))
import Dfreview.Types.Milestone (Context (..), ReportComment (..))

-- | The sentences of a text with a count of usage in them: a number within
-- two words of users, transactions, validators, wallets, teams and the
-- like. Dates, versions, CIP numbers, test counts, amounts of CC and the
-- projects of a workspace are removed first, because a number beside those
-- words is not a usage claim. Text a reader does not see is left out.
usageSentences :: Text -> [(Int, Text)]
usageSentences text = concatMap perLine (zip [1 ..] (T.splitOn "\n" (visible text)))
  where
    perLine (number, line) =
      [ (number, T.strip sentence)
      | sentence <- splitSentences line
      , T.length (T.strip sentence) >= 20
      , matches usageClaim (clean sentence)
      ]

-- | The sentences of one line.
splitSentences :: Text -> [Text]
splitSentences line = filter (not . T.null) (map T.strip (T.splitOn "\n" (replaceAll sentenceEnd "\n" line)))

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

-- | A count of a workspace's projects, as in "3 workspace projects", which
-- a package manager prints.
workspacePattern :: Regex
workspacePattern = regexI "\\b\\d[\\d,.]*\\s+(?:[A-Za-z-]+\\s+)?workspace projects\\b"

-- | A count of usage: a number, at most two words, and what is counted.
-- Teams, projects, partners and integrations are counted only in the
-- plural, since a year may stand before one, as in "a 2025 project".
usageClaim :: Regex
usageClaim =
  regexI
    "\\b\\d[\\d,.]*(?:\\s*(?:k|m|million|thousand)\\+?|\\+)?\\s+(?:[A-Za-z-]+\\s+){0,2}(?:users?|transactions?|validators?|wallets?|downloads?|installs?|dapps?|teams|projects|partners|integrations|tvl|contracts?|payments?|customers?|transfers?|volume|traffic)\\b"

-- | Up to ten usage claims of the delivery, each an unverified check.
usageChecks :: CheckInput -> [Check]
usageChecks input = map (one (inputRules input)) (take 10 claims)
  where
    claims =
      concatMap
        (usageSentences . ownText . reportBody)
        (contextDelivery (inputContext input))

one :: Rules -> (Int, Text) -> Check
one rules (number, sentence) =
  ( check
      rules
      "MS-CLAIM"
      Unverified
      ("Claim on line " <> T.pack (show number) <> " of the delivery report")
      ( "The report states \""
          <> cut 200 sentence
          <> "\" on line "
          <> T.pack (show number)
          <> ". It is listed for a person to check; usage is not assessed."
      )
  )
    { checkLine = Just number
    }
