-- | The signals that apply to particular kinds of milestone: steps that
-- need a node, deployments, wallets, recordings, docs, upstream pull
-- requests, security reviews, audits, adoption, payments and maintenance.
module Dfreview.Evidence.Signals.Kinds
  ( nodeSteps
  , deploymentUrl
  , walletShown
  , recording
  , docsEntry
  , upstreamPrs
  , securityReview
  , auditReport
  , adopters
  , usageSources
  , partClaimed
  , privateDeclared
  , maintenanceLines
  , performanceRun
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.List (find)
import Dfreview.Evidence.Artifacts (saysPrivate)
import Dfreview.Regex (Regex, allMatches, firstMatch, matches, regex, regexI)
import Dfreview.Text (sentenceList)
import Dfreview.Evidence.Signals.Facts

-- | The steps that need a node: update IDs, a CI run or log tied to the
-- network words, or a deployment on a shared network.
nodeSteps :: Facts -> Answer
nodeSteps facts
  | matches updateIdPattern text = Yes "update IDs for the steps that need a node"
  | matches ciRunPattern text && matches nodeWordPattern text = Yes "a CI run for the steps that need a node"
  | matches runOutputPattern text && matches nodeWordPattern text = Yes "a log for the steps that need a node"
  | matches nodeWordPattern text, Just _ <- commandOf text = No "The report names the network and a command, but no log, CI run or update IDs show that steps that need a node ran."
  | Map.null (factsReadmes facts) && matches readmeWordPattern text = CannotTell
  | otherwise = No "No network, steps, log or update IDs are given for the steps that need a node."
  where
    text = allText facts

-- | An update ID, or the fingerprint of a party ID.
updateIdPattern :: Regex
updateIdPattern = regex "(?<!::)\\b1220[0-9a-f]{64}\\b"

-- | A network the steps can run on.
nodeWordPattern :: Regex
nodeWordPattern = regexI "\\b(localnet|cn-quickstart|devnet|testnet|mainnet|sandbox|participants?|validators?)\\b"

-- | A run's output, pasted in the report.
runOutputPattern :: Regex
runOutputPattern = regexI "\\btest result: ok\\b|\\b\\d+ (?:passed|passing)\\b"

-- | A public URL of the deployment: a link whose label or line calls it
-- live or deployed on a host that is not a docs site or a registry.
deploymentUrl :: Facts -> Answer
deploymentUrl facts
  | matches liveWordPattern (criteriaText facts) || matches deployedPattern (criteriaText facts) =
      case deploymentLink of
        Just url -> Yes ("the deployment at " <> url)
        Nothing -> No "No public URL of the deployment is given."
  | otherwise = CannotTell
  where
    deploymentLink = firstMatch deployedLinkPattern (allText facts)

-- | The criteria say the delivery is live.
liveWordPattern :: Regex
liveWordPattern =
  regexI
    ( "\\b(?:is|are|be|been|goes|go|going|went|now)\\s+live\\b|\\bgo(?:es|ing)?-live\\b"
        <> "|\\blive\\s+(?:on|at)\\b|\\blive\\s+in\\s+production\\b"
    )

-- | The criteria say a deployment.
deployedPattern :: Regex
deployedPattern = regexI "\\b(deployed|deployment of|hosted)\\b"

-- | A link to a host that is not a docs site or a registry, called live
-- or deployed.
deployedLinkPattern :: Regex
deployedLinkPattern =
  regexI
    ( "\\b(?:live|deployed|hosted|demo)\\b[^\\n]{0,80}(?:https?://(?!docs\\.|github\\.com|npmjs\\.com"
        <> "|crates\\.io|pypi\\.org)[\\w.-]+)"
    )

-- | One paragraph that says which wallet the flow was tested with, on
-- which network, and shows connect and sign or a recording.
walletShown :: Facts -> Answer
walletShown facts
  | Just one <- firstMaybe good = Yes one
  | matches walletTestedPattern text = No "The report says which wallet the flow was tested with, but the same paragraph does not say on which network or show connect, sign and the result."
  | matches walletWordPattern text = No "A wallet flow is described, but the report does not say which wallet it was tested with."
  | otherwise = No "The report does not say which wallet the flow was tested with, or show it."
  where
    text = allText facts
    good =
      [ paragraph
      | paragraph <- T.splitOn "\n\n" text
      , matches walletTestedPattern paragraph
      , matches networkWordPattern paragraph
      , matches (regexI "\\bconnect\\w*|\\bsign\\w*") paragraph || matches videoPattern paragraph
      ]

-- | The report says a flow was tested with a wallet.
walletTestedPattern :: Regex
walletTestedPattern = regexI "\\b(?:tested|verified|demonstrated|works? with)\\b[^.\\n]{0,80}\\bwallets?\\b"

-- | A word for a wallet.
walletWordPattern :: Regex
walletWordPattern = regexI "\\bwallets?\\b"

-- | A network the flow can run on.
networkWordPattern :: Regex
networkWordPattern = regexI "\\b(?:LocalNet|DevNet|TestNet|MainNet)\\b"

-- | A video or screenshot of the flows, on a line that does not say it is
-- available on request.
recording :: Facts -> Answer
recording facts
  | not (null said) = Yes (sentenceList said)
  | otherwise = No "No video or screenshot of the flows is given."
  where
    text = T.unlines [line | line <- T.lines (allText facts), not (matches onRequestPattern line)]
    said =
      ["a recording" | matches videoPattern text]
        <> ["a screenshot" | matches picturePattern text]

-- | "Available on request" gives nothing to anyone yet.
onRequestPattern :: Regex
onRequestPattern = regexI "\\bon request\\b|\\bupon request\\b"

-- | A docs site, or the docs in the delivered repository.
docsEntry :: Facts -> Answer
docsEntry facts
  | Just url <- firstMatch docsHostPattern text = Yes ("the docs entry point (" <> url <> ")")
  | otherwise = No "No docs URL or index page is given."
  where
    text = allText facts

-- | A host that serves a docs site.
docsHostPattern :: Regex
docsHostPattern =
  regexI "https?://(?:docs\\.[\\w.-]+|[\\w.-]+\\.github\\.io|[\\w.-]+\\.gitbook\\.io|[\\w.-]+\\.readthedocs\\.io|docs\\.rs)\\b"

-- | A pull request, full or short.
upstreamPrs :: Facts -> Answer
upstreamPrs facts
  | matches pullPattern text || matches shortPullPattern text = Yes "the pull requests"
  | otherwise = No "No pull request is linked."
  where
    text = allText facts

shortPullPattern :: Regex
shortPullPattern = regex "(?<![\\w/.@-])[\\w.-]+/[\\w.-]+#\\d+\\b"

-- | One paragraph on security with something a reader can open.
securityReview :: Facts -> Answer
securityReview facts
  | Just one <- firstMaybe good = Yes one
  | otherwise = No "The report does not say how security was reviewed or what was found."
  where
    good =
      [ "a paragraph on security, with a link"
      | paragraph <- T.splitOn "\n\n" (allText facts)
      , matches securityWordsPattern paragraph
      , not (null (mdLinks paragraph))
      ]

-- | The words on security.
securityWordsPattern :: Regex
securityWordsPattern = regexI "\\b(threat model|security review|audit\\w*|findings?|severity|vulnerabilit\\w*|pen-?test\\w*)\\b"

-- | The links of a text.
mdLinks :: Text -> [Text]
mdLinks text = [url | url <- hitsOf linkPattern text]
  where
    linkPattern = regex "https?://[^\\s<>()\\[\\]\"']+"
    hitsOf pattern = mapMaybe headMaybe . hits pattern
    headMaybe (x : _) = Just x
    headMaybe [] = Nothing

-- | One paragraph on the audit, with a link, a PDF or finding IDs.
auditReport :: Facts -> Answer
auditReport facts
  | Just one <- firstMaybe good = Yes one
  | otherwise = No "No auditor, scope, audited commit or audit report is given."
  where
    good =
      [ showsWhat paragraph
      | paragraph <- T.splitOn "\n\n" (allText facts)
      , matches auditWordsPattern paragraph
      , showsWhat paragraph /= ("" :: Text)
      ]
    showsWhat paragraph
      | matches (regex "https?://") paragraph = "a paragraph on the audit, with a link"
      | matches (regexI "\\.pdf\\b") paragraph = "a paragraph on the audit, with a PDF"
      | matches findingIdPattern paragraph = "a paragraph on the audit, with findings by ID or severity"
      | otherwise = ""

-- | A finding's ID or severity.
findingIdPattern :: Regex
findingIdPattern = regexI "\\b[A-Z]{2,6}-\\d{2}-\\d{3}\\b|\\b(?:critical|high|medium|low|informational)\\b"

-- | The words on an audit.
auditWordsPattern :: Regex
auditWordsPattern = regexI "\\b(audit\\w*|auditors?)\\b"


-- | The adopters, with links, or a comment by another account.
adopters :: Facts -> Answer
adopters facts
  | hasLinkedAdopters = Yes "the adopters, with links"
  | matches commentLinkPattern text = Yes "a link to a comment on an issue"
  | matches partyIdPattern text = Yes "party IDs"
  | otherwise = No "No adopter or evaluator is named with a link, and no other account commented on the issue before the report."
  where
    text = allText facts
    hasLinkedAdopters =
      any linked (T.lines text)
    linked line = matches adopterWordsPattern line && matches (regex "https?://") line

-- | A word that names who uses the work.
adopterWordsPattern :: Regex
adopterWordsPattern =
  regexI
    ( "\\b(?:adopt\\w*|evaluators?|integrators?|customers?|partners?|featured apps?|testimonials?)\\b"
        <> "|\\b(?:used|in use|in production) (?:by|at)\\b|\\bfeedback (?:from|by)\\b"
        <> "|\\b(?:early|beta|pilot|external|independent|outside|third[- ]party)\\s+(?:users?|teams?|testers?|projects?|developers?|validators?)\\b"
    )

-- | A link to one comment of an issue.
commentLinkPattern :: Regex
commentLinkPattern = regexI "/issues/\\d+#issuecomment-\\d+"

-- | A party ID.
partyIdPattern :: Regex
partyIdPattern = regex "\\b[A-Za-z0-9_.:-]{1,185}::1220[0-9a-f]{64}\\b"

-- | Every amount of Canton Coin that the report states has a link on the
-- same line. The bot does not judge the numbers; this only asks whether a
-- reader can find where each one comes from.
usageSources :: Facts -> Answer
usageSources facts
  | null claims = CannotTell
  | not (null unsourced) = No (T.pack (show (length unsourced)) <> " usage numbers have no source, for example: " <> T.take 120 (firstOf unsourced))
  | otherwise = Yes "a link next to each usage number found"
  where
    text = allText facts
    claims = map T.strip (allMatches ccAmountPattern text)
    unsourced = [claim | claim <- claims, not (any (lineHasSource claim) (T.lines text))]
    lineHasSource claim line = claim `T.isInfixOf` line && matches (regex "https?://") line

-- | An amount in CC, or a part of a tiered payment named.
partClaimed :: Facts -> Answer
partClaimed facts
  | not (null said) = Yes (sentenceList said)
  | otherwise = No "The report does not say which part, period or tier is claimed."
  where
    text = allText facts
    said =
      [ "an amount (" <> amount <> ")"
      | Just amount <- [firstMatch ccAmountPattern text]
      ]
        <> [ "a part named (" <> part <> ")"
           | Just part <- [firstMatch partNamedPattern text]
           ]

-- | An amount in Canton Coins.
ccAmountPattern :: Regex
ccAmountPattern = regexI "\\b\\d{1,3}(?:,\\d{3})+\\s*(?:\\$?CC|Canton Coins?)\\b|\\b\\d+(?:\\.\\d+)?\\s*[kKmM]?\\s*CC\\b"

-- | A part of a payment, by number, by place or by month.
partNamedPattern :: Regex
partNamedPattern =
  regexI
    ( "\\b(?:tiers?|tranches?|quarters?|months?|parts?|periods?|payments?|instal(?:l)?ments?)\\s+#?(?:\\d+|[A-H])\\b"
        <> "|\\b(?:TM\\d+|Q[1-4])\\b"
        <> "|\\b(?:first|second|third|fourth|fifth|final|last|\\d+(?:st|nd|rd|th))\\s+(?:[\\w-]+\\s+)?(?:tiers?|tranches?|quarters?|months?|parts?|periods?|payments?|instal(?:l)?ments?)\\b"
        <> "|\\b(?:January|February|March|April|May|June|July|August|September|October|November|December)\\s+\\d{4}\\b"
        <> "|\\bmonthly\\s+(?:payments?|tranches?|claims?)\\b|\\bpartial(?:ly)?\\b"
    )

-- | The report says evidence went to the committee only, or is private.
privateDeclared :: Facts -> Answer
privateDeclared facts
  | saysPrivate (allText facts) = Yes "a note on evidence given in private"
  | otherwise = CannotTell

-- | A release, pull request, CI run or advisory, linked where maintenance
-- or a fix is named.
maintenanceLines :: Facts -> Answer
maintenanceLines facts
  | matches advisoryPattern text = Yes "a security advisory"
  | Just line <- found = Yes (linkedKind line <> ", linked where maintenance or a fix is named")
  | otherwise = No "No release, pull request, CI run or advisory is linked for the maintenance period."
  where
    text = allText facts
    found =
      find
        (\line -> matches maintWordsPattern line && matches maintLinkPattern line)
        (T.lines text)

-- | What was linked, by its kind.
linkedKind :: Text -> Text
linkedKind line
  | matches (regexI "/pull\\b") line = "a pull request"
  | matches (regexI "/actions/runs\\b") line = "a CI run"
  | otherwise = "a release"

-- | The words that say what was maintained or fixed.
maintWordsPattern :: Regex
maintWordsPattern =
  regexI
    ( "\\b(?:maintenance|maintain\\w*|sla|uptime|support period|security patch\\w*"
        <> "|dependency (?:updates?|upgrades?|bumps?)|patch\\w*|vulnerabilit\\w*|advisor(?:y|ies)"
        <> "|security (?:fix\\w*|updates?)|(?:bug[- ]?|hot)?fix(?:es|ed|ing)?)\\b"
    )

-- | A release, pull request or CI run of a repository.
maintLinkPattern :: Regex
maintLinkPattern = regexI "github\\.com/[\\w.-]+/[\\w.-]+/(?:releases|pull|actions/runs)\\b"

-- | An advisory of a security fix.
advisoryPattern :: Regex
advisoryPattern =
  regexI
    ( "github\\.com/[\\w.-]+/[\\w.-]+/security/advisories\\b"
        <> "|\\b(?:GHSA-[\\w-]+|RUSTSEC-\\d{4}-\\d+|CVE-\\d{4}-\\d+)\\b"
    )

-- | One paragraph with a measure of performance and what shows it.
performanceRun :: Facts -> Answer
performanceRun facts
  | Just one <- firstMaybe good = Yes one
  | otherwise = No "No metric, duration, environment or log is given for the performance run."
  where
    good =
      [ showsWhat paragraph
      | paragraph <- T.splitOn "\n\n" (allText facts)
      , showsWhat paragraph /= ("" :: Text)
      ]
    showsWhat paragraph
      | Just measure <- firstMatch perfWordsPattern paragraph =
          if matches (regex "https?://") paragraph
            then "a measure of performance (" <> measure <> "), with a link"
            else
              if matches (regex "```") paragraph
                then "a measure of performance (" <> measure <> "), with output in a code block"
                else ""
      | otherwise = ""

-- | The words of a measure of performance.
perfWordsPattern :: Regex
perfWordsPattern =
  regexI "\\b(throughput|latency|tps|benchmark\\w*|load test\\w*|stress test\\w*|duration|sustained|\\d+\\s*(?:ms|req/s|rps|hours?|h))\\b"
