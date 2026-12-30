-- | The signals of what stands behind a delivery beyond its code: a
-- security review, an audit report, adopters, usage on the network, a part
-- of the work that is claimed or private, maintenance, and a performance
-- run. Each signal reads the delivery report and answers whether it gives
-- what the checklist item asks.
module Dfreview.Evidence.Signals.Assurances
  ( securityReview
  , auditReport
  , adopters
  , usageSources
  , partClaimed
  , privateDeclared
  , maintenanceLines
  , performanceRun
  ) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Url (bareUrlPattern, isWeb)
import Dfreview.Checks.Usage (CountPatterns, countOf, sentencesCounting, splitSentences)
import Dfreview.Evidence.Artifacts (offersOnRequest, saysPrivate, updatePattern)
import Dfreview.Evidence.Checklist.Words (Condition (..))
import Dfreview.Evidence.Kinds (auditWords, docsWords, notInternal, penetrationTest)
import Dfreview.Evidence.Signals.Conditions (condition, criteriaCountApps)
import Dfreview.Evidence.Signals.Facts
import Dfreview.Markdown (Heading (..), Link (..), Outline (..), links, outline, plain)
import Dfreview.Regex (Regex, allMatches, firstMatch, matches, regex, regexI, regexSource, replaceAll)
import Dfreview.Text (cut, plural, sentenceList)
import Dfreview.Types.Milestone (Context (..))

-- | One paragraph on security with a web link, which a reader can open. An
-- e-mail address, which GitHub links too, shows no review.
securityReview :: Facts -> Answer
securityReview facts
  | any showsReview (T.splitOn "\n\n" (allText facts)) = Yes "a paragraph on security, with a link"
  | otherwise = No "No paragraph of the report says, with a link, how security was reviewed or what was found."
  where
    showsReview paragraph = matches securityWordsPattern paragraph && any (isWeb . linkUrl) (links paragraph)

-- | The words on security.
securityWordsPattern :: Regex
securityWordsPattern =
  regexI ("\\b(threat model|security review|" <> auditWords <> "|findings?|severity|vulnerabilit\\w*|" <> penetrationTest <> ")\\b")

-- | One paragraph on the audit, with a PDF or the ID of a finding. Another
-- link or severities alone may be less than the audit report, and a PDF on
-- security that no word calls an audit may be a firm's review, so the answer
-- asks for the report, but leaves it undecided where the milestone is an
-- audit: the ask would stop the review there.
auditReport :: Facts -> Answer
auditReport facts
  | any (matches auditShownPattern) onAudit = Yes "a paragraph on the audit, with a PDF or the ID of a finding"
  | mayShowAudit && condition CondAuditMilestone facts = Unclear noReport
  | otherwise = No noReport
  where
    onAudit = paragraphsOn auditWordsPattern
    mayShowAudit = any (matches auditHintPattern) onAudit || any (matches auditShownPattern) (paragraphsOn securityWordsPattern)
    paragraphsOn topic = filter (matches topic) (T.splitOn "\n\n" (allText facts))
    noReport = "No paragraph of the report speaks of an audit and gives a PDF of the audit report."

-- | The words on an audit that is not the team's own ('notInternal'), also on
-- its status and on the auditing firm, which 'auditWords' leaves out, and in a
-- file's name such as @Audit_Report.pdf@ or @AuditReport.pdf@.
auditWordsPattern :: Regex
auditWordsPattern = regexI (notInternal <> "\\b(?:" <> auditWords <> "|audit status|auditing firm)\\b|audit_?report")

-- | What shows an audit: a PDF, as its report is, or the ID of a finding.
auditShownPattern :: Regex
auditShownPattern = regexI "\\.pdf\\b|\\b[A-Z]{2,6}-\\d{2}-\\d{3}\\b"

-- | What may lead to an audit report or sum it up: a link or a severity.
auditHintPattern :: Regex
auditHintPattern = regexI (regexSource bareUrlPattern <> "|\\b(?:critical|high|medium|low|informational)\\b")

-- | The adopters' party IDs, the adopters with links, a link to a comment
-- on an issue, or a comment another account posted on the issue before
-- the report. An adopter's link stands on a line that speaks of adopters or
-- in a list whose heading names them. Where the criteria count two or more
-- apps or validators, only party IDs do, and with either comment, code cannot
-- tell: it may be an adopter's, and the checklist does not count EC-16 as
-- missing then. With neither, the answer says whether the adopters are named
-- with links.
adopters :: Facts -> Answer
adopters facts
  | givesPartyIds text = Yes "party IDs"
  | criteriaCountApps facts =
      if linksComment || othersCommented
        then Unclear (noPartyIds <> ", but a comment may confirm them.")
        else
          No . T.unwords $
            (noPartyIds <> ".")
              : ["The review found the adopters, with links." | hasLinkedAdopters]
  | hasLinkedAdopters = Yes "the adopters, with links"
  | linksComment = Yes "a link to a comment on an issue"
  | othersCommented = Yes "comments on the issue by other accounts"
  | otherwise =
      No
        ( "No line that speaks of adopters or evaluators, and none that starts a list item under a heading that names them, has a link, "
            <> "and nobody but the grantee and the reviewers commented on the issue before the report."
        )
  where
    text = allText facts
    noPartyIds = "The criteria count apps or validators, and the report does not give a party ID for each"
    linksComment = matches commentLinkPattern text
    othersCommented = not (null (contextOthers (factsContext facts)))
    hasLinkedAdopters =
      any linked (T.lines text) || any (matches bareUrlPattern) (adopterItems text)
    linked line = any (`matches` unlisted line) [adopterWordsPattern, adopterLabelPattern, usesAfterLinkPattern] && matches bareUrlPattern line
    -- an adopter word that is only one item of a list of other things, on
    -- a line with no use verb, names nobody: "the network surface
    -- (validators, Featured Apps, CC price)"
    unlisted line
      | matches useVerbPattern line = line
      | otherwise = replaceAll listedAdopterPattern "" line

-- | The lines that start a list item under a heading that names adopters.
adopterItems :: Text -> [Text]
adopterItems text =
  [ line
  | (number, line) <- zip [1 ..] (T.lines text)
  , number `elem` outlineItemLines shape
  , Just heading <- [find ((< number) . headingLine) lastFirst]
  , matches adopterHeadingPattern (headingText heading)
  ]
  where
    shape = outline text
    lastFirst = reverse (outlineHeadings shape)

-- | A heading that names adopters, as "Adopters and evaluators", "Adoption" or
-- "Teams using the SDK". The title of a milestone, as "Milestone 2: Builder
-- Adoption", names none, and neither does a heading on documents, on what is
-- there for integrators, on the delivery's own samples and examples or on
-- feedback that went into the code.
adopterHeadingPattern :: Regex
adopterHeadingPattern =
  regexI
    ( "^(?!.*\\b(?:"
        <> docsWords
        <> "|examples?|samples?|demo|for (?:[\\w-]+ ){0,2}(?:"
        <> adopterNouns
        <> "))\\b)(?:.*\\b(?:adopters|evaluators|integrators|customers|partners|featured apps)\\b|(?:\\W|\\d)*adoption\\b|.*\\b(?:"
        <> adopterNouns
        <> ")\\s+(?:actively\\s+)?(?:using|running|building on|integrating|adopting|evaluating)\\b)"
    )

-- | A word that names who uses the work.
adopterWordsPattern :: Regex
adopterWordsPattern = regexI adopterWords

-- | An adopter word that is one item of a list of other things, with a
-- comma on one side and a comma or a bracket on the other.
listedAdopterPattern :: Regex
listedAdopterPattern =
  regexI
    ( "(?<=,)\\s*(?:"
        <> adopterWords
        <> ")\\s*(?=[,)])|(?<=\\()\\s*(?:"
        <> adopterWords
        <> ")\\s*(?=,)"
    )

-- | The words that name who uses the work.
adopterWords :: Text
adopterWords =
  "\\b(?:adopt\\w*|evaluators?|integrators?|customers?|partners?|featured apps?|testimonials?)\\b"
    <> "|\\b(?:used|in use|in production) (?:by|at)\\b|\\bfeedback (?:from|by)\\b"
    <> "|\\b(?:early|beta|pilot|external|independent|outside|third[- ]party)\\s+(?:users?|teams?|testers?|projects?|developers?|validators?)\\b"

-- | A list of adopters under a label at the head of a line, "Teams using
-- the library: ...", or in a table's first cell, "| Teams | ... |", in
-- bold marks or none. "Users can now ..." is no label, and neither is
-- "Users in the EU sign in at https://...", where the colon is the
-- address's.
adopterLabelPattern :: Regex
adopterLabelPattern =
  regexI
    ( "^(?:[\\s>|*_+-]|\\d{1,9}[.)])*(?:"
        <> adopterNouns
        <> ")[*_]*(?:[ \\t]+(?:using|running|on|that|who|which|with|building|built|integrating|adopting|in)\\b[^:|\\n]{0,40})?[ \\t]*[:|](?!//)"
    )

-- | The nouns, in the plural, for those who use the work.
adopterNouns :: Text
adopterNouns =
  "users|teams|projects|validators|apps|dapps|applications|companies|organi[sz]ations"
    <> "|wallets|exchanges|integrators|customers|partners|adopters|evaluators"

-- | A linked name that uses the work, read right after the link: "[Acme
-- Pay](...) uses the SDK", "Acme Pay (https://acme.io) is running it";
-- not "the client uses [tonic](...)".
usesAfterLinkPattern :: Regex
usesAfterLinkPattern =
  regexI
    ( "(?:\\]\\([^)\\s]*\\)|https?://[^\\s)]+\\)?)[*_]*[ \\t]+(?:(?:is|are|now|also|has|have|already)[ \\t]+){0,2}"
        <> useVerbs
    )

-- | A verb of using the work.
useVerbPattern :: Regex
useVerbPattern = regexI ("\\b" <> useVerbs)

-- | The verbs of using the work, each form written out. The stems that
-- "Dfreview.Evidence.Kinds" reads in the criteria would also take a noun
-- in the report's line, such as "adopters" or "integration".
useVerbs :: Text
useVerbs = "(?:uses|use|using|runs|run|running|integrates|integrate|integrated|integrating|adopted|adopts|adopt|deploys|deploy|deployed)\\b"

-- | A link to one comment of an issue.
commentLinkPattern :: Regex
commentLinkPattern = regexI "/issues/\\d+#issuecomment-\\d+"

-- | Whether the text gives the party IDs of the adopters: two or more
-- different ones, leaving out a single party ID on a line about a payment
-- or a payout, or on the line right under one. A party ID given alone is
-- the grantee's own, whatever words stand beside it.
givesPartyIds :: Text -> Bool
givesPartyIds text = length (nubOrd (concat (zipWith others ("" : filled) filled))) > 1
  where
    -- the lines that are not blank
    filled = filter (not . T.null . T.strip) (T.lines text)
    others before line = case allMatches partyIdPattern line of
      [_] | any (matches payoutPattern) [before, line] -> []
      found -> found

-- | A party ID.
partyIdPattern :: Regex
partyIdPattern = regex "\\b[A-Za-z0-9_.:-]{1,185}::1220[0-9a-f]{64}\\b"

-- | The words of a payment or a payout.
payoutPattern :: Regex
payoutPattern = regexI "\\b(?:payments?|payouts?|paid|payable)\\b"

-- | Every sentence of the report that gives a usage number has a source
-- on its line: a link, or an update or party ID. A link to a video, or to
-- a file uploaded to GitHub or Google Drive ('videoPattern'), is none,
-- since EC-17 asks for a source a reviewer can query. The bot does not
-- judge the numbers; this only asks whether a reader can find where each
-- one comes from.
usageSources :: Facts -> Answer
usageSources facts
  | null claims = CannotTell
  | not (null unsourced) =
      No ("No source is given for " <> plural (length unsourced) "sentence" <> " with a usage number, for example: " <> example)
  | otherwise = Yes "a source next to each usage number found"
  where
    -- the sentences with a usage number, each with whether its line has a source
    claims =
      [ (claim, hasSource line)
      | line <- T.lines (withoutMarks (allText facts))
      , claim <- sentencesCounting usageNumbers line
      ]
    unsourced = [claim | (claim, False) <- claims]
    hasSource line =
      any (not . matches videoPattern) (allMatches bareUrlPattern line)
        || any (`matches` line) [partyIdPattern, updatePattern]
    -- without the colon of a sentence that leads into a list
    example = cut 120 (T.dropWhileEnd (== ':') (plain (firstOf unsourced)))

-- | A usage number, as EC-17 names what one counts: users or accounts,
-- Canton parties or transactions, not teams, and no amount of Canton Coin,
-- which is a payment. A singular describes another word, as in "3 user
-- guides", unless the word count follows it, as in "User count: 20,000".
usageNumbers :: CountPatterns
usageNumbers = countOf "users|accounts|parties|transactions|(?:user|account|party|transaction)(?=\\s+count\\b)"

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

-- | The report says some evidence went to the committee only, or sits
-- where the public cannot read it: a sentence has the words of
-- 'privateOnlyPattern', offers something on request, or its words for
-- private evidence ('saysPrivate') say how something was given to the
-- committee, the Foundation, the reviewers or the champion. An e-mail about
-- a payout or a complaint, and tests an outside reviewer shared in private,
-- declare no evidence.
privateDeclared :: Facts -> Answer
privateDeclared facts
  | any declares (splitSentences (allText facts)) = Yes "a note on evidence given in private"
  | otherwise = CannotTell
  where
    declares sentence =
      matches privateOnlyPattern sentence
        || offersOnRequest sentence
        || (saysPrivate sentence && all (`matches` sentence) [givenPattern, toCommitteePattern])

-- | The words that say evidence went to the committee only, is under an
-- NDA or under confidentiality, or is in a private repository.
privateOnlyPattern :: Regex
privateOnlyPattern =
  regexI
    ( "\\bcommittee[- ]only\\b|\\bonly (?:to|with) the committee\\b|\\bunder (?:[\\w-]+ ){0,2}(?:NDA|confidentiality)\\b"
        <> "|\\bprivate repo(?:s|sitory|sitories)?\\b"
    )

-- | A verb that says something was given or went to someone.
givenPattern :: Regex
givenPattern = regexI "\\b(?:went|sent|shared|supplied|provided|given|submitted|disclosed|forwarded|e-?mailed)\\b"

-- | The committee, the Foundation, the reviewers or the champion, as the
-- ones something is given to, with at most four words before the name.
toCommitteePattern :: Regex
toCommitteePattern = regexI "\\b(?:to|with)\\s+(?:[\\w'-]+\\s+){0,4}(?:committee|foundation|reviewers?|champion|T&O|tech (?:&|and) ops)\\b"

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
          if matches bareUrlPattern paragraph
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
