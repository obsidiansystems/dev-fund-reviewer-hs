-- | The conditions of the evidence checklist: whether an item applies to
-- this milestone at all. Most read the words of the criteria, as does
-- whether they count apps or validators, which the adopters signal asks.
-- The signal of a published package finds a version in the report as the
-- promise of one is found in a criterion ('namesPublishedVersion'), and
-- that of the wallet flow takes no tool for a wallet ('toolNames'). What is
-- asked for steps that need a node depends on the networks that the
-- criteria put them on ('onlyOnSharedNetworks').
module Dfreview.Evidence.Signals.Conditions
  ( condition
  , criteriaCountApps
  , namesPublishedVersion
  , onlyOnSharedNetworks
  , toolNames
  ) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Usage (splitSentences)
import Dfreview.Evidence.Artifacts (Artifact (..), ArtifactKind (..), artifactsIn)
import Dfreview.Evidence.Checklist.Words (Condition (..), Kind (..))
import Dfreview.Evidence.Kinds (beforeNoun, docsWords, ledgerStep, localNetworks, namesOwnReview, namesPackage, negationWords, numeral, ownProduction, ownValidators, saidIn, sharedNetworkPattern, sharedNetworks, usedByCount, userNouns, verbsOfUse, withoutAdoption)
import Dfreview.Evidence.Signals.Facts
import Dfreview.Evidence.Signals.Live (article, openCode, registries, saysLive, takenFrom)
import Dfreview.Regex (Regex, allCaptures, matches, regexI, regexSource, replaceAll)
import Dfreview.Spec.Reference (milestoneWord, numKey, numberPattern, shortWord)
import Dfreview.Types.Claim (ClaimInput (..), VerifiedClaim (..))
import Dfreview.Types.Evidence (CriterionEvidence (..), CriterionState (..), Mapping (..))
import Dfreview.Types.Milestone (Context (..), Spec (..))

-- | Whether a condition of the checklist holds on this milestone.
condition :: Condition -> Facts -> Bool
condition = \case
  CondAlways -> const True
  CondNever -> const False
  CondCantVerify -> const False
  CondVersionedDelivery -> versionedDelivery
  CondCriteriaSayReproducible -> anyCriterion (matches reproduciblePattern)
  CondOnlyEvidence -> onlyEvidence
  CondPublishesPackage -> publishesPackage
  CondCriteriaPromiseVersion -> criteriaPromiseVersion
  CondCriteriaNameOutputs -> criteriaNameOutputs
  CondCriteriaNameNetwork -> not . null . networkSteps
  CondCriteriaSayLive -> anyCriterion (any saysLive . clausesOf . ownProduction)
  CondCriteriaNameWallet -> anyCriterion (matches walletPattern)
  CondCriteriaNamePrs -> anyCriterion (matches prsPattern)
  CondSecurityClaims -> anyCriterion (\text -> matches securityPattern text || namesOwnReview text)
  CondAuditMilestone -> auditMilestone
  CondCriteriaCountAdopters -> anyCriterion (not . null . adopterCounts)
  CondTieredPayment -> \facts -> matches tieredPattern (criteriaText facts <> "\n" <> issueText facts)
  CondChangeWords -> changeWords

-- | Whether one of the criteria passes the test, each read by itself: the
-- number one ends with ("Canton 3.4") counts nothing in the next.
anyCriterion :: (Text -> Bool) -> Facts -> Bool
anyCriterion test = any test . criteriaTexts

-- | The clauses of a text: its sentences, cut at semicolons too.
clausesOf :: Text -> [Text]
clausesOf = concatMap splitSentences . T.splitOn ";"

-- | A pattern that matches where one of these does.
anyOf :: [Text] -> Regex
anyOf = regexI . T.intercalate "|"

-- | Whether the delivery has a version to name: a repository at a commit,
-- a kind that delivers code, or a package the report claims.
versionedDelivery :: Facts -> Bool
versionedDelivery facts =
  not (null (contextTargets (factsContext facts)))
    || any (`Set.member` kindsOfFacts facts) [Code, Deployed, Integration]
    || matches packageClaimPattern (allText facts)

-- | A criterion whose only evidence is paths the code checks did not
-- find: a criterion with no evidence, whose cited claims are all report
-- lines that hold only backticked paths. What the paths named was looked
-- up by the MS-FILES checks, so a miss there is the criterion's only
-- evidence gone.
onlyEvidence :: Facts -> Bool
onlyEvidence facts = any deadPathsOnly (criteriaIn [NoEvidence] facts)
  where
    deadPathsOnly criterion = case Map.lookup (criterionEvidenceItem criterion) (mappingsOf facts) of
      -- a criterion the map cites nothing for has no evidence to lose
      Just mapping | claims@(_ : _) <- mappingClaims mapping -> all reportPathsOnly claims
      _ -> False
    reportPathsOnly ident = case Map.lookup ident (claimsOf facts) of
      Just claim -> case claimInput claim of
        ReportText{} -> onlyPaths (citedTextOf facts claim)
        _ -> False
      Nothing -> False
    onlyPaths text =
      any isPath (artifactsIn text) && all isPath (artifactsIn text)
    isPath artifact = artifactKind artifact == KindPath

-- | The report says a package is published, by its version or in words, a
-- criterion promises one, or the checks looked one up.
publishesPackage :: Facts -> Bool
publishesPackage facts =
  anyCriterion (matches publishPattern) facts
    || matches packageClaimPattern text
    || saidIn publishedPattern (withoutMarks text)
    || not (null (checksOf facts "MS-VERSION"))
  where
    text = allText facts

-- | The words that say a package is published on a registry. npm and
-- Maven as the tool that builds it say nothing of that, but Maven does as
-- the place a package goes to or is taken from.
publishPattern :: Regex
publishPattern =
  anyOf
    [ "\\b(?!" <> buildTool <> ")(?:" <> registries <> ")\\b"
    , "\\b" <> beforeRegistry <> "maven\\b"
    , "\\bpublish\\w*\\s+(?:v\\d+|version\\s+\\d+)\\.\\d+"
    ]

-- | The words before the registry that a package goes to or is taken from,
-- as in "to npm" and "on the public npm registry".
beforeRegistry :: Text
beforeRegistry = "(?:to |" <> takenFrom <> ")" <> article

-- | npm and Maven as the tool that builds, not the registry: npm with one
-- of its commands or its own major version ("npm ci", "npm 10"), not with
-- a longer version, which is a package's ("npm v1.0.0"), and Maven by
-- itself, not Maven Central or a Maven package.
buildTool :: Text
buildTool =
  "npm\\s+(?:ci|i|install|test|t|run|start|audit|exec|pack|scripts?|workspaces?|(?:version )?(?:[v>=≥]+ ?)?\\d+)\\b(?!\\.\\w)"
    <> "|maven\\b(?!\\s+(?:central|packages?|artifacts?)\\b)"

-- | The words that say a package, a component, a binary, a library, a
-- crate or an image was published or released, or anything on a registry:
-- the two in one sentence with at most two words between, as "the DPM
-- component is published", and no negation among them. Code released under
-- a licence or as open source is none, unless its sentence goes on to a
-- scope or a registry, as in "published under our scope on npm".
publishedPattern :: Regex
publishedPattern =
  anyOf
    [ release <> between <> beforeRegistry <> "(?:" <> registries <> ")"
    , "(?:" <> release <> between <> package <> "|" <> package <> between <> release <> ")\\b(?!" <> opened <> ")"
    ]
  where
    release = "\\b(?:publish|releas)\\w*"
    package = "(?:packages?|components?|binar(?:y|ies)|librar(?:y|ies)|crates?|images?)"
    between = "(?: (?!(?:" <> negationWords <> ")\\b)\\S*[^\\s.]){0,2} "
    opened = "(?:" <> openCode <> ")(?!(?:[^.\\n]|\\.\\d)*\\b(?:scope|" <> registries <> ")\\b)"

-- | The criteria promise a version: a package, or a version named beside
-- the words for publishing or releasing it. A package that only the
-- report names is no promise, nor is one whose registry page stands only
-- behind the words of a link, and neither a licence's version ("released
-- under Apache 2.0") nor that of the platform or a tool ("published with
-- support for Canton 3.4") is the delivery's.
criteriaPromiseVersion :: Facts -> Bool
criteriaPromiseVersion facts = any namesPackage (criteriaMarkdown facts) || anyCriterion versioned facts
  where
    versioned criterion = matches packageClaimPattern criterion || namesPublishedVersion criterion

-- | Whether the text names the delivery's version beside the words for
-- publishing or releasing it, a licence's and the platform's left out.
namesPublishedVersion :: Text -> Bool
namesPublishedVersion =
  matches promiseVersionPattern
    . replaceAll platformPattern "the platform"
    . replaceAll licencePattern "the licence"

-- | A version named beside the words for publishing or releasing it,
-- after them or before, or before the registry it is taken from. That of a
-- pre-release ("v1.0.0-rc.1") counts, and a line of versions ("3.4.x")
-- promises no one version.
promiseVersionPattern :: Regex
promiseVersionPattern =
  regexI
    ( "\\b(?:publish\\w*|releas\\w*)\\b[^.\\n]{0,60}\\bv?\\d+\\.\\d+(?:\\.\\d+)?\\b(?!\\.x)"
        <> "|\\b(?:v|version\\s+)\\d+\\.\\d+(?:\\.\\d+)?(?:-[\\w.]*\\w)?\\b[^.\\n]{0,40}\\b(?:publish\\w*|releas\\w*|"
        <> takenFrom
        <> article
        <> "(?:"
        <> registries
        <> "))\\b"
    )

-- | A licence named with its version: "Apache 2.0", "AGPL-3.0-or-later",
-- "CC BY-SA 4.0", "the Mozilla Public License, version 2.0".
licencePattern :: Regex
licencePattern =
  regexI
    ( "\\b(?:Apache(?: Software)?|A?GPL|LGPL|MPL|EPL|EUPL|(?:Public|Business Source) Licen[cs]e|CC[- ]?BY(?:[- ](?:SA|NC|ND))*)"
        <> "(?:[\\s,-]+(?:Licen[cs]e|Version))*"
        <> "[\\s,v-]*\\d+(?:\\.\\d+)*(?:-(?:only|or-later))?\\b"
    )

-- | The platform named with its version: "Canton 3.4", "Daml SDK 3.4.9",
-- "Daml-LF 2.1", "LF 2.1", "dpm 3.4.9", "Splice 0.5.1", "protocol version
-- 34"; or a tool, a language or a standard with its own: "Node >= 22.14",
-- "OpenAPI 3.1". Not the end of a longer name, as "acme-daml v1.0", and
-- not npm, as "npm v1.0.0" is the version of a package there.
platformPattern :: Regex
platformPattern =
  regexI
    ( "(?<![\\w.@-])(?:(?:Canton|Daml(?:[\\s-]+(?:SDK|LF))?|LF|dpm|Splice|"
        <> toolNames
        <> ")(?:[\\s-]+(?:protocol|version))*|protocol[\\s-]+version)"
        <> "[\\s>=≥-]*v?\\d+(?:\\.\\d+)*\\b"
    )

-- | The tools, languages and standards a delivery is built or tested with
-- or follows. Their versions are not its own.
toolNames :: Text
toolNames = "Node(?:\\.?js)?|Java|JDK|Kotlin|Scala|Go|Rust|Python|TypeScript|\\.NET|Docker|Playwright|OpenAPI|JSON-RPC|OAuth|TLS"

-- | A sentence names an audit as the delivery, with no word that says the
-- audit is only being prepared for or is no part of this milestone, and
-- with no other milestone's number.
auditMilestone :: Facts -> Bool
auditMilestone facts = anyCriterion (any good . splitSentences) facts
  where
    good sentence =
      matches auditMilestonePattern sentence
        && not (matches auditPrepPattern sentence)
        && all (all own) (allCaptures namedMilestone sentence)
    own number = Just (numKey number) == fmap numKey (specMilestone (contextSpec (factsContext facts)))

-- | The words that say an audit is the delivery: an audit or a security
-- review by someone independent, its findings, firm or report, or an
-- auditor who reviews the work or is named for it ("Selected Independent
-- Auditor: ..."). An auditor named for something else says nothing of it,
-- nor does a report the work prints ("an audit report of all transfers").
auditMilestonePattern :: Regex
auditMilestonePattern =
  anyOf
    [ "\\b(?:independent|third[- ]party|external)\\s+(?:[\\w-]+\\s+)?(?:(?:audits?|security (?:reviews?|assessments?))\\b|auditors?:)"
    , "\\baudit\\s+(?:by|findings|firm)\\b|\\baudited by\\b"
    , "\\baudit\\s+report\\b(?!\\s+(?:of|on|for)\\s+(?:all|every|each)\\b)"
    , "\\bauditors?\\s+(?:reviews?|reviewed|audits?|audited|assess\\w*|examin\\w*)\\b"
    ]

-- | The words that say the audit is only being prepared for, comes later
-- or is out of scope.
auditPrepPattern :: Regex
auditPrepPattern =
  regexI
    ( "\\b(?:prepar\\w*|readiness|ready for|ahead of|in advance of|follows?|later|planned|next milestone"
        <> "|out of scope|not (?:in|part of))\\b"
    )

-- | A milestone named as the one something comes with, by its number.
namedMilestone :: Regex
namedMilestone = regexI ("\\b(?:in|by) (?:" <> milestoneWord <> "|" <> shortWord <> ")\\s*(" <> numberPattern <> ")\\b")

-- | A clause of the report says the scope changed: it has a change word,
-- or it calls a part of the milestone's work out of scope. "v1 is out of
-- scope" names a limit of the work, and "no items were deferred" says that
-- nothing changed.
changeWords :: Facts -> Bool
changeWords facts = any said (clausesOf (replaceAll noChangePattern "" (allText facts)))
  where
    said clause = matches changeWordsPattern clause || all (`matches` clause) [outOfScopePattern, workPattern]

-- | A negation, or the word findings, with the rest of its clause. A
-- change word there changes no scope, as in "D2 was not deferred", or in
-- the review findings that were deferred, which EC-G4 names.
noChangePattern :: Regex
noChangePattern =
  regexI
    ( "\\bfindings?\\b"
        <> upTo clauseEnd
        <> "|\\b(?:"
        <> negationWords
        <> "|neither|none|nothing)\\b"
        <> upTo (changeInBracket <> "|" <> clauseEnd)
    )
  where
    upTo end = "(?:" <> bracket <> "|.)*?(?=" <> end <> ")"
    -- "no item (D1 to D5) was deferred" is one clause, and "D2 is not
    -- ready (deferred to Milestone 3)" is two
    bracket = "\\([^)\\n]*\\)"
    changeInBracket = "\\((?=[^)\\n]*" <> regexSource changeWordsPattern <> ")"
    -- a punctuation mark, a table's bar, or a word that starts the next
    -- clause; not the comma of a list, "changed, dropped or deferred"
    clauseEnd = "[.!?;:](?!\\w)|,(?!\\s*(?:[\\w-]+,?\\s+){0,2}or\\b)|\\s[-–]\\s|—|[)|]|\\b(?:and|but|so|because)\\b|$"

-- | The words of a scope change.
changeWordsPattern :: Regex
changeWordsPattern =
  regexI
    ( "\\b(deferred|descoped|de-?prioriti[sz]ed|postponed|moved to (?:M|milestone)\\s*\\d+"
        <> "|scope (?:change|adjustment|flexibility|amendment)|amendment|amended scope)\\b"
    )

-- | The words for what the work leaves out.
outOfScopePattern :: Regex
outOfScopePattern = regexI "\\bout of scope\\b"

-- | The milestone's work: a criterion, a deliverable, an item, or one by
-- its id. The milestone itself is none, since "v1 is out of scope for this
-- milestone" names a limit of the work too.
workPattern :: Regex
workPattern = regexI "\\b(?:criteri(?:on|a)|deliverables?|items?|[DA]\\d{1,2})\\b"

-- | The words that say the criteria are reproducible from the docs. The
-- name of a document ("a getting started guide"), the platform's CN
-- Quickstart and a defect to reproduce say nothing of it.
reproduciblePattern :: Regex
reproduciblePattern =
  anyOf
    [ "\\breproduc\\w+\\b(?!\\s+(?:defects?|bugs?|issues?|errors?|failures?)\\b)"
    , "\\b(?:(?<!\\bcn[- ])quick ?start|step[- ]by[- ]step|getting started)\\b(?!\\s+(?:" <> docsWords <> "|doc|pages?|sections?|templates?|repos?)\\b)"
    , "\\bfrom the docs alone\\b"
    , "\\b(?:new )?(?:evaluator|developer|reviewer|user) can (?:clone|run|build|follow|reproduce)\\b"
    ]

-- | A step of the delivery's own that needs a node: work done on a
-- network ("tests pass on LocalNet", "TestNet deployment", "upgrade
-- MainNet"), a flow run end to end, or a step on the ledger. A network
-- that is only named ("before MainNet launch"), an example or a course
-- that is end to end, and the Ledger API by name are no such steps.
networkPattern :: Regex
networkPattern =
  anyOf
    [ "\\b(?:on|to|against|in|using|with|over) (?:(?:the|a|an|its|our|both|live|running|local|public|shared|fresh) )*" <> network <> "\\b"
    , "\\btest(?:s|ed|ing)? on [^.;()\\n]{0,40}\\([^.;()\\n]{0,40}\\b" <> network <> "\\b"
    , "\\bupgrad(?:es?|ed|ing) " <> network <> "\\b"
    , "\\b" <> network <> "[ -](?:(?:and )?[\\w/-]+[ -])?" <> steps <> "\\b"
    , "\\b(?:on-?ledger|between parties|(?:across|multiple|two|several) participants|" <> ledgerStep <> ")\\b"
    , "\\b" <> endToEnd <> "[ -](?:[\\w/-]+ ){0,3}" <> steps <> "\\b"
    , "\\b" <> steps <> "(?: [\\w-]+){0,2} " <> endToEnd <> "\\b"
    ]
  where
    network = "(?:canton |splice |global synchronizer )?(?:" <> sharedNetworks <> "|(?:daml |dpm )?" <> localNetworks <> ")"
    endToEnd = "(?:end[- ]to[- ]end|e2e)"
    steps =
      "(?:deployments?|validations?|instances?|environments?|flows?|workflows?|scenarios?|steps?|runs?|logs?|test(?:s|ed|ing)?"
        <> "|demo(?:s|nstrations?)?|transactions?|transfers?|payments?|settle\\w*)"

-- | The criteria that name steps of the delivery's own that need a node
-- ('networkPattern'), without what they say of others' use.
networkSteps :: Facts -> [Text]
networkSteps = filter (matches networkPattern) . map withoutAdoption . criteriaTexts

-- | Whether the criteria put the steps that need a node on a network that
-- others can reach, and none of them on one that a team starts itself.
onlyOnSharedNetworks :: Facts -> Bool
onlyOnSharedNetworks facts = any (matches sharedNetworkPattern) steps && not (any (matches localNetworkPattern) steps)
  where
    steps = networkSteps facts

-- | One of 'localNetworks' by its name.
localNetworkPattern :: Regex
localNetworkPattern = regexI ("\\b" <> localNetworks <> "\\b")

-- | A wallet, or the words of a wallet flow.
walletPattern :: Regex
walletPattern =
  regexI
    ( "\\b(wallets?|CIP-?0?103|dapp api)\\b"
        <> "|\\bconnect(?:s|ing)? (?:a |the )?wallet\\b|\\bsign(?:s|ing)? (?:a |the )?(?:transaction|message)\\b"
    )

-- | A pull request that the work opens, merges or gets approved, one to a
-- repository the criteria name, or work given upstream. A pull request
-- that others open, that is reviewed or that CI runs on does not count,
-- and neither does an upstream release that the work follows.
prsPattern :: Regex
prsPattern =
  anyOf
    [ "\\b(?:open(?:s|ed|ing)?(?![- ]source)|rais(?:e[sd]?|ing)|creat\\w*|fil(?:e[sd]?|ing)|propos\\w*|post\\w*|link\\w*|" <> given <> ")\\b[^.;()\\n]{0,60}\\b" <> pulls <> "\\b"
    , "\\b" <> pulls <> "\\b[^.;()\\n]{0,60}\\b(?:submitted|opened|merged|raised|accepted|landed|filed|upstream)\\b"
    , "\\b" <> pulls <> "(?:(?:,| and)? #\\d+)* (?:to|into|against|in) (?:" <> repository <> "|the [\\w.-]+ repo(?:s|sitor(?:y|ies))?\\b)"
    , "\\bcontribut\\w+ (?:to|into) " <> repository
    , "\\bdraft (?:[\\w-]+ )?" <> pulls <> "\\b"
    , "\\b" <> pulls <> " approved\\b"
    , "\\bupstream(?:ed|ing| " <> pulls <> ")\\b"
    , "\\bupstream (?:the|an?|our|all|these|those) "
    , "\\b(?:" <> given <> ")\\b[^.;()\\n]{0,40}\\bupstream\\b"
    ]
  where
    pulls = "(?:pull requests?|PRs?)"
    given = "submit\\w*|merg\\w*|land(?:s|ed|ing)?|accepted|contribut\\w*"
    repository = "(?:the )?[\\w.-]+/[\\w.-]+\\b"

-- | The words on security.
securityPattern :: Regex
securityPattern = regexI "\\b(secur\\w*|threat model\\w*|vulnerab\\w*|authori[sz]ation|attacks?|exploits?)\\b"

-- | A count of people or apps that use the work, with what it counts as
-- its group: the noun or nouns before a verb of using it ("7 external
-- projects/teams demonstrate a workflow", "two teams or ecosystem builders
-- actively evaluating the testnet"), or after "used by" and a number
-- ("used by three partner apps"). The delivery's own samples and
-- examples are no adopters, and neither are its own validators that run
-- the work on a network for tests ("2 validators run the bridge on
-- TestNet").
countAdoptersPattern :: Regex
countAdoptersPattern =
  regexI
    ( "\\b"
        <> numeral
        <> "\\+?\\s+(?!"
        <> ownValidators
        <> ")"
        <> counted
        <> "(?:\\s+or\\s+(?:[\\w-]+\\s+){0,2}?(?:builders?|"
        <> userNouns
        <> "))?\\s+(?:(?:are\\s+)?actively\\s+)?(?:"
        <> verbsOfUse
        <> "|in production|demonstrat\\w*|evaluat\\w*|tr(?:y|ie[sd]|ying)|(?:giv\\w*|gave) feedback)\\b|"
        <> usedByCount
        <> "(?:\\+?\\s+"
        <> counted
        <> "\\b(?!\\s+"
        <> userNouns
        <> "))?|\\badopt(?:ed|ion) by\\b"
    )
  where
    counted = beforeNoun <> "(" <> userNouns <> ")"

-- | What each count of adopters in a criterion counts, as the groups of
-- 'countAdoptersPattern'. The users of a load test are no adopters.
adopterCounts :: Text -> [[Text]]
adopterCounts = concatMap (allCaptures countAdoptersPattern) . filter (not . matches loadTestPattern) . clausesOf

-- | The words of a load test and its simulated users.
loadTestPattern :: Regex
loadTestPattern = regexI "\\b(?:load|stress|soak|performance|scale)[- ]test\\w*|\\b(?:concurrent|simulated|synthetic|virtual) (?:users?|clients?|validators?)\\b"

-- | The criteria count two or more apps or validators that use the work,
-- each with a party ID a reviewer can look up.
criteriaCountApps :: Facts -> Bool
criteriaCountApps = anyCriterion (any (matches appsPattern) . usersCounted)
  where
    -- the users the criterion counts, leaving out a count of one
    usersCounted = concat . adopterCounts . replaceAll onePattern ""

-- | A count of one.
onePattern :: Regex
onePattern = regexI "\\b(?:one|1)\\b"

-- | Apps or validators.
appsPattern :: Regex
appsPattern = regexI "\\b(?:d?apps?|applications?|validators?)\\b"

-- | A part of a tiered payment, in the criteria, the issue or the
-- proposal.
tieredPattern :: Regex
tieredPattern =
  regexI
    ( "\\b(per (?:month|quarter|featured app|app|validator|user|tier)|tranches?|tiers?|TM\\d"
        <> "|bonus|quarterly payments?|monthly payments?)\\b"
    )

-- | One of the criteria names what a program prints. Its Markdown is read,
-- where code keeps its backticks, and its text too, since the address of a
-- link in the Markdown has a full stop, which ends a clause.
criteriaNameOutputs :: Facts -> Bool
criteriaNameOutputs facts = any (matches outputsPattern) (criteriaTexts facts <> criteriaMarkdown facts)

-- | A criterion that names what a program prints: fields named in code,
-- which keeps its backticks only in the criterion's Markdown, or the word
-- field or column, in one clause with the word for printing. A semicolon
-- joins the items of a criterion's list.
outputsPattern :: Regex
outputsPattern =
  regexI
    ( "\\b(outputs?|reports?|prints?|shows?|displays?|lists?|emits?)\\b[^.;\\n]{0,80}"
        <> "(?:`[^`]+`|\\bfields?\\b|\\bcolumns?\\b)"
        <> "|\\b(?:fields?|columns?)\\b[^.;\\n]{0,40}\\b(?:outputs?|reports?)\\b"
    )
