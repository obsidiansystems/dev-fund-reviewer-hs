-- | The conditions of the evidence checklist: whether an item applies to
-- this milestone at all. Most read the words of the criteria, as does
-- whether they count apps or validators, which the adopters signal asks.
module Dfreview.Evidence.Signals.Conditions
  ( condition
  , criteriaCountApps
  ) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Usage (splitSentences)
import Dfreview.Evidence.Artifacts (Artifact (..), ArtifactKind (..), artifactsIn)
import Dfreview.Evidence.Checklist.Words (Condition (..), Kind (..))
import Dfreview.Evidence.Kinds (beforeNoun, docsWords, ledgerStep, numeral, ownProduction, ownValidators, sharedNetworks, usedByCount, userNouns, withoutAdoption)
import Dfreview.Evidence.Signals.Facts
import Dfreview.Regex (Regex, allCaptures, matches, regexI, replaceAll)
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
  CondCriteriaNameOutputs -> \facts -> matches outputsPattern (criteriaText facts)
  CondCriteriaNameNetwork -> anyCriterion (matches networkPattern . withoutAdoption)
  CondCriteriaSayLive -> criteriaSayLive
  CondCriteriaNameWallet -> \facts -> matches walletPattern (criteriaText facts)
  CondCriteriaNamePrs -> \facts -> matches prsPattern (criteriaText facts)
  CondSecurityClaims -> \facts -> matches securityPattern (criteriaText facts)
  CondAuditMilestone -> auditMilestone
  CondCriteriaCountAdopters -> anyCriterion (not . null . adopterCounts)
  CondTieredPayment -> \facts -> matches tieredPattern (criteriaText facts <> "\n" <> issueText facts)
  CondChangeWords -> \facts -> matches changeWordsPattern (allText facts)

-- | Whether one of the criteria passes the test, each read by itself: the
-- number one ends with ("Canton 3.4") counts nothing in the next.
anyCriterion :: (Text -> Bool) -> Facts -> Bool
anyCriterion test = any test . criteriaTexts

-- | The clauses of a criterion: its sentences, cut at semicolons too.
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
      Just mapping -> all reportPathsOnly (mappingClaims mapping)
      Nothing -> False
    reportPathsOnly ident = case Map.lookup ident (claimsOf facts) of
      Just claim -> case claimInput claim of
        ReportText{} -> onlyPaths (citedTextOf facts claim)
        _ -> False
      Nothing -> False
    onlyPaths text =
      any isPath (artifactsIn text) && all isPath (artifactsIn text)
    isPath artifact = artifactKind artifact == KindPath

-- | The report says a package is published, a criterion promises one, or
-- the checks looked one up.
publishesPackage :: Facts -> Bool
publishesPackage facts =
  anyCriterion (matches publishPattern) facts
    || matches packageClaimPattern (allText facts)
    || not (null (checksOf facts "MS-VERSION"))

-- | The words that say a package is published on a registry. npm and
-- Maven as the tool that builds it say nothing of that, but Maven does as
-- the place a package goes to or is taken from.
publishPattern :: Regex
publishPattern =
  anyOf
    [ "\\b(?!" <> buildTool <> ")(?:" <> registries <> ")\\b"
    , "\\b(?:to |" <> takenFrom <> ")" <> article <> "maven\\b"
    , "\\bpublish\\w*\\s+(?:v\\d+|version\\s+\\d+)\\.\\d+"
    ]

-- | npm and Maven as the tool that builds, not the registry: npm with one
-- of its commands or its own major version ("npm ci", "npm 10"), not with
-- a longer version, which is a package's ("npm v1.0.0"), and Maven by
-- itself, not Maven Central or a Maven package.
buildTool :: Text
buildTool =
  "npm\\s+(?:ci|i|install|test|t|run|start|audit|exec|pack|scripts?|workspaces?|(?:version )?(?:[v>=≥]+ ?)?\\d+)\\b(?!\\.\\w)"
    <> "|maven\\b(?!\\s+(?:central|packages?|artifacts?)\\b)"

-- | The registries a package or an image is published on.
registries :: Text
registries = "npm|crates?\\.io|pypi|maven|nuget|(?:package|oci|container|docker|helm) registr(?:y|ies)"

-- | The criteria promise a version: a package, or a version named beside
-- the words for publishing or releasing it. A package that only the
-- report names is no promise, and neither a licence's version ("released
-- under Apache 2.0") nor that of the platform or a tool ("published with
-- support for Canton 3.4") is the delivery's.
criteriaPromiseVersion :: Facts -> Bool
criteriaPromiseVersion = anyCriterion $ \criterion ->
  matches packageClaimPattern criterion
    || matches promiseVersionPattern (replaceAll platformPattern "the platform" (replaceAll licencePattern "the licence" criterion))

-- | A version named beside the words for publishing or releasing it,
-- after them or before, or before the registry it is taken from. A line
-- of versions ("3.4.x") promises no one version.
promiseVersionPattern :: Regex
promiseVersionPattern =
  regexI
    ( "\\b(?:publish\\w*|releas\\w*)\\b[^.\\n]{0,60}\\bv?\\d+\\.\\d+(?:\\.\\d+)?\\b(?!\\.x)"
        <> "|\\b(?:v|version\\s+)\\d+\\.\\d+(?:\\.\\d+)?\\b[^.\\n]{0,40}\\b(?:publish\\w*|releas\\w*|"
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
    ( "\\b(?:Apache(?: Software)?|A?GPL|LGPL|MPL|EPL|EUPL|(?:Public|Business Source) Licen[cs]e|CC[- ]?BY(?:[- ](?:SA|NC|ND))*)(?:[\\s,-]+(?:Licen[cs]e|Version))*"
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

-- | The tools, languages and standards a delivery is built with or
-- follows. Their versions are not its own.
toolNames :: Text
toolNames = "Node(?:\\.?js)?|Java|JDK|Kotlin|Scala|Go|Rust|Python|TypeScript|\\.NET|Docker|OpenAPI|JSON-RPC|OAuth|TLS"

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

-- | The words of a scope change, not "no findings were deferred".
changeWordsPattern :: Regex
changeWordsPattern =
  regexI
    ( "\\b(deferred|descoped|de-?prioriti[sz]ed|postponed|out of scope|moved to (?:M|milestone)\\s*\\d+"
        <> "|scope (?:change|adjustment|flexibility|amendment)|amendment|amended scope)\\b"
    )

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
    network = "(?:canton |splice |global synchronizer )?(?:local ?net|" <> sharedNetworks <> "|cn-quickstart|(?:daml |dpm )?sandbox)"
    endToEnd = "(?:end[- ]to[- ]end|e2e)"
    steps =
      "(?:deployments?|validations?|instances?|environments?|flows?|workflows?|scenarios?|steps?|runs?|logs?|test(?:s|ed|ing)?"
        <> "|demo(?:s|nstrations?)?|transactions?|transfers?|payments?|settle\\w*)"

-- | A clause of a criterion says the delivery is live. One about docs, a
-- video, a repository or another publication says so only where it names
-- a service too ("the dashboard and its docs are live").
criteriaSayLive :: Facts -> Bool
criteriaSayLive = anyCriterion (any live . clausesOf . ownProduction)
  where
    live clause = matches livePattern clause && (matches servicePattern clause || not (matches publicationPattern clause))

-- | The words for a service or an app that is deployed, not those before
-- the name of a publication, as in "API docs" and "demo video".
servicePattern :: Regex
servicePattern =
  regexI
    ( "\\b(?:d?apps?|applications?|services?|products?|facilitators?|dashboards?|explorers?|portals?|web ?sites?|front-?ends?|apis?|servers?"
        <> "|nodes?|bots?|bridges?|demos?|endpoints?|instances?|public deployment)\\b(?!\\s+"
        <> publications
        <> ")"
    )

-- | What is published, not deployed.
publicationPattern :: Regex
publicationPattern = regexI ("\\b" <> publications)

-- | The words for a publication: docs, videos and courses, code and its
-- releases.
publications :: Text
publications = "(?:" <> docsWords <> "|videos?|recordings?|webinars?|workshops?|courses?|repos?|repositor(?:y|ies)|images?|charts?|matrix|releases?)\\b"

-- | The delivery is live, on a host, in the criteria's words; deployed
-- to or hosted on LocalNet alone, a participant or validator, a registry
-- or a code host is not, with an adjective before it or none ("on a
-- public GitHub repository"), and neither is code publicly available
-- there or as a package ("a publicly available npm package"). Neither is
-- code that is used in production or ready for it, nor a test in
-- production-like conditions.
livePattern :: Regex
livePattern =
  regexI
    ( "\\b(?:is|are|be|been|goes|go|going|went|now)\\s+live\\b|\\bgo(?:es|ing)?-live\\b"
        <> "|\\blive\\s+(?:on|at)\\b|\\blive\\s+in\\s+production\\b"
        <> "|(?<!\\buse )(?<!\\bused )\\bin production\\b(?!-|\\s+(?:scenarios?|conditions?|code)\\b)"
        <> "|\\b(?:running|available|deployed) on "
        <> sharedNetworks
        <> "\\b"
        <> "|\\bpublic (?:url|endpoint|instance|deployment)\\b"
        <> "|\\b(?:deployed (?:to|on|at)|hosted (?:at|on))\\b(?! "
        <> noHost
        <> ")|\\bpublic(?:ly)? (?:available|accessible)\\b(?! "
        <> takenFrom
        <> noHost
        <> "| (?:"
        <> takenFrom
        <> "|as )?"
        <> package
        <> "|"
        <> openCode
        <> ")"
    )
  where
    noHost = article <> "(?:" <> localNetAlone <> "|local\\b(?! net\\b)|sandbox|docker|(?:[\\w-]+ )?(?:participants?|validators?)\\b|" <> codeHost <> ")"
    -- not "LocalNet and DevNet" or "LocalNet/DevNet"
    localNetAlone = "(?:canton )?local ?net(?![\\s,/&]+(?:(?:and|then|to|on)\\s+){0,2}(?:canton )?" <> sharedNetworks <> ")"
    -- a registry, a code host or a package, which may also follow
    -- "publicly available" with no word between
    package = article <> "(?:" <> codeHost <> "|(?:packages?|crates?|librar(?:y|ies)|source code)\\b)"
    -- the words for opening code: "under the MIT licence", "as open source"
    openCode = " under\\b| as open[- ]source"
    codeHost = registries <> "|crates|github|gitlab|registr(?:y|ies)|repos?\\b|repositor(?:y|ies)"

-- | The words before the place a package or code is taken from: "on npm",
-- "from crates.io".
takenFrom :: Text
takenFrom = "(?:on|via|from|through|in|at) "

-- | An article or "its", adjectives, both or neither: "a public GitHub
-- repository", "its own GitHub repository".
article :: Text
article = "(?:an? |the |our |its |their )?(?:(?:public|private|open(?:[- ]source)?|official|shared|own) )*"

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
-- projects/teams demonstrate a workflow"), or after "used by" and a
-- number ("used by three partner apps"). The delivery's own samples and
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
        <> "\\s+(?:uses?|using|adopt\\w*|integrat\\w*|run\\w*|deploy\\w*|onboard\\w*|in production"
        <> "|confirm\\w*|have|has|demonstrat\\w*|evaluat\\w*|tr(?:y|ie[sd]|ying)|(?:giv\\w*|gave) feedback)\\b|"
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
criteriaCountApps = anyCriterion (any (any (matches appsPattern)) . adopterCounts . replaceAll onePattern "")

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

-- | A criterion that names what a program prints.
outputsPattern :: Regex
outputsPattern =
  regexI
    ( "\\b(outputs?|reports?|prints?|shows?|displays?|lists?|emits?)\\b[^.\\n]{0,80}"
        <> "(?:`[^`]+`|\\bfields?\\b|\\bcolumns?\\b)"
        <> "|\\b(?:fields?|columns?)\\b[^.\\n]{0,40}\\b(?:outputs?|reports?)\\b"
    )
