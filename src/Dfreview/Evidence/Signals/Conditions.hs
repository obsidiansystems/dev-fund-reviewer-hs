-- | The conditions of the evidence checklist: whether an item applies to
-- this milestone at all. Most read the words of the criteria.
module Dfreview.Evidence.Signals.Conditions
  ( condition
  ) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Dfreview.Evidence.Artifacts (Artifact (..), ArtifactKind (..), artifactsIn)
import Dfreview.Evidence.Checklist (Condition (..), Kind (..))
import Dfreview.Regex (Regex, matches, regexI)
import Dfreview.Types.Evidence (CriterionEvidence (..), CriterionState (..), Mapping (..))
import Dfreview.Types.Claim (ClaimInput (..), VerifiedClaim (..))
import Dfreview.Types.Milestone (Context (..))
import Dfreview.Evidence.Signals.Facts

-- | Whether a condition of the checklist holds on this milestone.
condition :: Condition -> Facts -> Bool
condition = \case
  CondAlways -> const True
  CondNever -> const False
  CondCantVerify -> const False
  CondVersionedDelivery -> versionedDelivery
  CondCriteriaSayReproducible -> \facts -> matches reproduciblePattern (criteriaText facts)
  CondOnlyEvidence -> onlyEvidence
  CondPublishesPackage -> publishesPackage
  CondCriteriaPromiseVersion -> criteriaPromiseVersion
  CondCriteriaNameOutputs -> \facts -> matches outputsPattern (criteriaText facts)
  CondCriteriaNameNetwork -> \facts -> matches networkPattern (criteriaText facts)
  CondCriteriaSayLive -> \facts -> matches livePattern (criteriaText facts)
  CondCriteriaNameWallet -> \facts -> matches walletPattern (criteriaText facts)
  CondCriteriaNamePrs -> \facts -> matches prsPattern (criteriaText facts)
  CondSecurityClaims -> \facts -> matches securityPattern (criteriaText facts)
  CondAuditMilestone -> auditMilestone
  CondCriteriaCountAdopters -> \facts -> matches countAdoptersPattern (criteriaText facts)
  CondTieredPayment -> \facts -> matches tieredPattern (criteriaText facts <> "\n" <> issueText facts)
  CondChangeWords -> \facts -> matches changeWordsPattern (allText facts)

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
        ReportText {} -> onlyPaths (citedTextOf facts claim)
        _ -> False
      Nothing -> False
    onlyPaths text =
      any isPath (artifactsIn text) && all isPath (artifactsIn text)
    isPath artifact = artifactKind artifact == KindPath

-- | The report says a package is published, a criterion promises one, or
-- the checks looked one up.
publishesPackage :: Facts -> Bool
publishesPackage facts =
  matches publishPattern (criteriaText facts)
    || matches packageClaimPattern (allText facts)
    || not (null (checksOf facts "MS-VERSION"))

-- | The words that say a package is published on a registry.
publishPattern :: Regex
publishPattern =
  regexI
    ( "\\b(?:npm|crates?\\.io|pypi|maven|nuget|(?:package|oci|container|docker|helm) registr(?:y|ies))\\b"
        <> "|\\bpublish\\w*\\s+(?:v\\d+|version\\s+\\d+)\\.\\d+"
    )

-- | The criteria promise a version: a package, or a version named beside
-- the words for publishing or releasing it.
criteriaPromiseVersion :: Facts -> Bool
criteriaPromiseVersion facts =
  matches packageClaimPattern (allText facts)
    || matches promiseVersionPattern (criteriaText facts)

-- | A version named beside the words for publishing or releasing it.
promiseVersionPattern :: Regex
promiseVersionPattern =
  regexI "\\b(?:publish\\w*|releas\\w*)\\b[^.\\n]{0,60}\\bv?\\d+\\.\\d+(?:\\.\\d+)?\\b"

-- | A sentence names an audit as the delivery, with no word that says the
-- audit is only being prepared for.
auditMilestone :: Facts -> Bool
auditMilestone facts = any good sentences
  where
    sentences = T.splitOn "\n" (criteriaText facts)
    good sentence = matches auditMilestonePattern sentence && not (matches auditPrepPattern sentence)

-- | The words that say an audit is the delivery.
auditMilestonePattern :: Regex
auditMilestonePattern =
  regexI
    ( "\\b(?:independent|third[- ]party|external)\\s+(?:[\\w-]+\\s+)?audits?\\b"
        <> "|\\baudit\\s+(?:report|by|findings|firm)\\b|\\bauditors?\\b|\\baudited by\\b"
    )

-- | The words that say the audit is only being prepared for.
auditPrepPattern :: Regex
auditPrepPattern = regexI "\\b(?:prepar\\w*|readiness|ready for|ahead of|in advance of)\\b"

-- | The words of a scope change, not "no findings were deferred".
changeWordsPattern :: Regex
changeWordsPattern =
  regexI
    ( "\\b(deferred|descoped|de-?prioriti[sz]ed|postponed|out of scope|moved to (?:M|milestone)\\s*\\d+"
        <> "|scope (?:change|adjustment|flexibility|amendment)|amendment|amended scope)\\b"
    )

-- | The words that say the criteria are reproducible from the docs.
reproduciblePattern :: Regex
reproduciblePattern =
  regexI
    ( "\\b(reproduc\\w+|quick ?start|from the docs alone|step[- ]by[- ]step|getting started)\\b"
        <> "|\\b(?:new )?(?:evaluator|developer|reviewer|user) can (?:clone|run|build|follow|reproduce)\\b"
    )

-- | A network a criterion names for the delivery's own steps.
networkPattern :: Regex
networkPattern =
  regexI
    ( "\\b(localnet|devnet|testnet|mainnet|cn-quickstart|(?:canton|daml|dpm) sandbox|on-?ledger"
        <> "|ledger api|between parties|(?:across|multiple|two|several) participants)\\b"
    )

-- | The delivery is live, on a host, in the criteria's words.
livePattern :: Regex
livePattern =
  regexI
    ( "\\b(?:is|are|be|been|goes|go|going|went|now)\\s+live\\b|\\bgo(?:es|ing)?-live\\b"
        <> "|\\blive\\s+(?:on|at)\\b|\\blive\\s+in\\s+production\\b|\\bin production\\b"
        <> "|\\b(?:running|available|deployed) on (?:devnet|testnet|mainnet)\\b"
        <> "|\\bpublic (?:url|endpoint|instance|deployment)\\b"
    )

-- | A wallet, or the words of a wallet flow.
walletPattern :: Regex
walletPattern =
  regexI
    ( "\\b(wallets?|CIP-?0?103|dapp api)\\b"
        <> "|\\bconnect(?:s|ing)? (?:a |the )?wallet\\b|\\bsign(?:s|ing)? (?:a |the )?(?:transaction|message)\\b"
    )

-- | A pull request upstream.
prsPattern :: Regex
prsPattern =
  regexI
    ( "\\b(pull requests?|PRs?|upstream)\\b"
        <> "|\\bcontribut\\w+ (?:to|into) (?:the )?[\\w.-]+/[\\w.-]+\\b"
    )

-- | The words on security.
securityPattern :: Regex
securityPattern = regexI "\\b(secur\\w*|threat model\\w*|vulnerab\\w*|authori[sz]ation|attacks?|exploits?)\\b"

-- | A count of people or apps that use the work.
countAdoptersPattern :: Regex
countAdoptersPattern =
  regexI
    ( "\\b(?:\\d+|one|two|three|four|five|six|seven|eight|nine|ten)\\+?\\s+(?:[\\w-]+\\s+){0,2}?"
        <> "(?:adopters?|evaluators?|users?|teams?|projects?|companies|organi[sz]ations?"
        <> "|validators?|featured apps?|apps?|dapps?|integrators?|customers?|partners?)"
        <> "\\s+(?:use|using|adopt\\w*|integrat\\w*|run\\w*|deploy\\w*|onboard\\w*|in production"
        <> "|confirm\\w*|have|has)\\b|\\badopt(?:ed|ion) by\\b|\\bused by (?:at least )?\\d+\\b"
    )

-- | A part of a tiered payment, in the criteria, the issue or the
-- proposal.
tieredPattern :: Regex
tieredPattern =
  regexI
    ( "\\b(per (?:month|quarter|featured app|app|validator|user|tier)|tranches?|tiers?|TM\\d"
        <> "|bonus|quarterly payments?|monthly payments?)\\b"
    )


-- | A criterion that names what a program prints. (The prototype's
-- pattern was ported with "\b" written as a backspace character, so this
-- condition never held; it now uses word boundaries.)
outputsPattern :: Regex
outputsPattern =
  regexI
    ( "\\b(outputs?|reports?|prints?|shows?|displays?|lists?|emits?)\\b[^.\\n]{0,80}"
        <> "(?:`[^`]+`|\\bfields?\\b|\\bcolumns?\\b)"
        <> "|\\b(?:fields?|columns?)\\b[^.\\n]{0,40}\\b(?:outputs?|reports?)\\b"
    )
