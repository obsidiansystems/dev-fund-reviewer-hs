-- | What each checklist signal and condition reads, and what one says.
-- A signal is code's answer to one question of the checklist, from the
-- report's own text, the code checks, the delivered commits, the
-- READMEs and the criteria's evidence states — nothing reads the network
-- here, and no signal decides more than its own question.
module Dfreview.Evidence.Signals
  ( -- * What the signals read
    Facts (..)
  , factsOf
    -- * The answers
  , Answer (..)
  , signal
  , condition
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.List (find)
import Dfreview.Evidence.Artifacts (Artifact (..), ArtifactKind (..), artifactsIn, saysPrivate)
import Dfreview.Evidence.Checklist (Condition (..), Kind (..), Signal (..))
import Dfreview.Markdown (ownText)
import Dfreview.Regex (Regex, firstMatch, matches, regex, regexI)
import Dfreview.Regex qualified as R
import Dfreview.Text (sentenceList)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Evidence (CriterionEvidence (..), CriterionState (..), EvidenceMap (..), Mapping (..))
import Dfreview.Text (lineRange)
import Dfreview.Types.Claim (ClaimInput (..), VerifiedClaim (..))
import Dfreview.Types.Milestone (Criterion (..), Context (..), IssueRef (..), Proposal (..), ReportComment (..), Spec (..), Target (..))

-- | What the signals read. The report's own words, the code checks, the
-- delivered commits, the READMEs of the delivered repositories, and the
-- evidence states the map gave the criteria.
data Facts = Facts
  { factsContext :: Context
  , factsChecks :: [Check]
  , factsReadmes :: Map Text Text
  -- ^ Each delivered repository's README, by @owner/name@; a repository
  -- with none, or one that could not be read, is absent from the map.
  , factsCriteria :: [CriterionEvidence]
  , factsKinds :: Set Kind
  , factsMap :: Maybe EvidenceMap
  }

-- | The facts of a review, before the map's evidence states are read into
-- them: no criterion is decided and no README is given.
factsOf :: Context -> [Check] -> Facts
factsOf context checks =
  Facts
    { factsContext = context
    , factsChecks = checks
    , factsReadmes = Map.empty
    , factsCriteria = []
    , factsKinds = Set.empty
    , factsMap = Nothing
    }

-- | What one signal said.
data Answer
  = -- | The report gives what the item asks, and what it gives.
    Yes Text
  | -- | The report does not give it, and why.
    No Text
  | -- | Code cannot tell from what it read.
    CannotTell
  deriving stock (Eq, Show)

-- | What the text of the delivery report says, quotes left out.
reportText :: Facts -> Text
reportText facts = T.intercalate "\n\n" (map (ownText . reportBody) comments)
  where
    comments = contextDelivery (factsContext facts)

-- | What the grantee's later comments say.
laterText :: Facts -> Text
laterText facts = T.intercalate "\n\n" (map (ownText . reportBody) (contextLater (factsContext facts)))

-- | The report's text and the later comments', which the signals read
-- together.
allText :: Facts -> Text
allText facts = T.intercalate "\n" [reportText facts, laterText facts]

-- | The criteria's own words.
criteriaText :: Facts -> Text
criteriaText facts = T.intercalate "\n" (map criterionText (specCriteria (contextSpec (factsContext facts))))

-- | The READMEs, as one text.
readmeText :: Facts -> Text
readmeText facts = T.intercalate "\n\n" (Map.elems (factsReadmes facts))

-- | The checks of one rule.
checksOf :: Facts -> Text -> [Check]
checksOf facts rule = filter ((== rule) . checkRule) (factsChecks facts)

-- | Whether a rule has a failed check.
failedOf :: Facts -> Text -> Bool
failedOf facts rule = any ((== Fail) . checkStatus) (checksOf facts rule)

-- | Whether a rule has a check that passed.
passedOf :: Facts -> Text -> Bool
passedOf facts rule = any ((== Pass) . checkStatus) (checksOf facts rule)

-- | The kinds the milestone delivers.
kindsOfFacts :: Facts -> Set Kind
kindsOfFacts = factsKinds

-- | The evidence states the map gave the criteria, which the evidence-map
-- signal reads.
criteriaStates :: Facts -> [CriterionEvidence]
criteriaStates = factsCriteria

-- | The criteria whose state is one of the states.
criteriaIn :: [CriterionState] -> Facts -> [CriterionEvidence]
criteriaIn states facts = [one | one <- criteriaStates facts, criterionEvidenceState one `elem` states]

-- | Whether the report gives what the item asks, or why not.
signal :: Signal -> Facts -> Answer
signal = \case
  SignalNamedVersion -> namedVersion
  SignalEvidenceMap -> evidenceMap
  SignalLinksOpen -> linksOpen
  SignalAmendment -> amendment
  SignalTestSteps -> testSteps
  SignalVersionsStated -> versionsStated
  SignalNamedFiles -> namedFiles
  SignalPackagePublished -> packagePublished
  SignalSampleOutput -> sampleOutput
  SignalTestsExplained -> testsExplained
  SignalDocsMatch -> docsMatch
  SignalNodeSteps -> nodeSteps
  SignalDeploymentUrl -> deploymentUrl
  SignalWalletShown -> walletShown
  SignalRecording -> recording
  SignalDocsEntry -> docsEntry
  SignalUpstreamPrs -> upstreamPrs
  SignalSecurityReview -> securityReview
  SignalAuditReport -> auditReport
  SignalAdopters -> adopters
  SignalUsageSources -> usageSources
  SignalPartClaimed -> partClaimed
  SignalPrivateDeclared -> privateDeclared
  SignalMaintenanceLines -> maintenanceLines
  SignalPerformanceRun -> performanceRun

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

-- | The issue body, which the payment conditions read for the schedule.
issueText :: Facts -> Text
issueText facts = issueRefBody (contextIssue (factsContext facts))

-- | Whether the delivery has a version to name: a repository at a commit,
-- a kind that delivers code, or a package the report claims.
versionedDelivery :: Facts -> Bool
versionedDelivery facts =
  not (null (contextTargets (factsContext facts)))
    || any (`Set.member` kindsOfFacts facts) [Code, Deployed, Integration]
    || matches packageClaimPattern (allText facts)

-- | A package version the report claims, in backticks or a registry page.
packageClaimPattern :: Regex
packageClaimPattern = regex "`[\\w.-]+@\\d+\\.\\d+\\.\\d+[\\w.-]*`|npmjs\\.com/package/|crates\\.io/crates/|pypi\\.org/project/"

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

-- | The map's mappings, by the criterion they answer.
mappingsOf :: Facts -> Map Text Mapping
mappingsOf facts = case factsMap facts of
  Nothing -> Map.empty
  Just evidenceMap' -> Map.fromList [(mappingItem mapping, mapping) | mapping <- evidenceMapMappings evidenceMap']

-- | The claims the map cited, by their id.
claimsOf :: Facts -> Map Text VerifiedClaim
claimsOf facts = case factsMap facts of
  Nothing -> Map.empty
  Just evidenceMap' -> Map.fromList [(claimId claim, claim) | claim <- evidenceMapClaims evidenceMap']

-- | The lines of the report a claim cites.
citedTextOf :: Facts -> VerifiedClaim -> Text
citedTextOf facts claim = case claimInput claim of
  ReportText commentId from to -> fromMaybe "" (lineRange from to (linesOfComment facts commentId))
  _ -> ""

-- | The lines a reviewer reads of one comment of the report or later.
linesOfComment :: Facts -> Int -> Text
linesOfComment facts commentId = case find ((== commentId) . reportId) comments of
  Just comment -> ownText (reportBody comment)
  Nothing -> ""
  where
    comments = contextDelivery (factsContext facts) <> contextLater (factsContext facts)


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

-- | The signals, one function each --------------------------------------

-- | Every delivered commit is named by the report, a later comment, a
-- pull request into the repository, or a full commit SHA beside its name;
-- a commit taken as delivered because the report names none is a miss.
namedVersion :: Facts -> Answer
namedVersion facts
  | null targets && matches packageClaimPattern (allText facts) = Yes "the package versions"
  | null targets && matches pullPattern (allText facts) = Yes "the pull requests, which fix the version"
  | null targets = CannotTell
  | null unnamed = Yes (sentenceList (map targetRepo targets) <> " at the delivered versions")
  | otherwise = No (T.unwords [whyOne repo | repo <- unnamed])
  where
    targets = contextTargets (factsContext facts)
    text = allText facts
    unnamed = [targetRepo target | target <- targets, targetGuessed target, not (namedElsewhere (targetRepo target))]
    namedElsewhere repo =
      matches (regexI (escaped repo <> ".*|[\\s\\S]*" <> escaped repo)) ""
        || versionInLater repo (laterText facts)
        || matches (regexI ("github\\.com/" <> escaped repo <> "/pull/\\d+")) text
        || shaBeside repo text
    whyOne repo =
      "no fixed version is named for "
        <> repo
        <> "."
    escaped = T.concatMap (\c -> if c `elem` (".^$*+?()[]{}|\\" :: String) then "\\" <> T.singleton c else T.singleton c)

-- | A version a later comment gives for one repository.
versionInLater :: Text -> Text -> Bool
versionInLater repo later = matches (regexI ("\\b" <> escaped repo <> "\\b")) later && matches versionPattern later
  where
    versionPattern = regexI "(?<![\\w.@/-])v\\d+\\.\\d+\\.\\d+(?:-[\\w.]+)?(?![\\w.-])"
    escaped = T.concatMap (\c -> if c `elem` (".^$*+?()[]{}|\\" :: String) then "\\" <> T.singleton c else T.singleton c)

-- | A full commit SHA in the text, not in a link: the code checks take
-- versions from links and tags, so a SHA in the words names it only when
-- the repository's name stands in the same paragraph.
shaBeside :: Text -> Text -> Bool
shaBeside repo text = any both (T.splitOn "\n\n" text)
  where
    both paragraph = matches shaPattern paragraph && matches (regexI ("\\b" <> escaped repo <> "\\b")) paragraph
    shaPattern = regex "(?<![\\w/.-])[0-9a-f]{40}(?![\\w/.-])"
    escaped = T.concatMap (\c -> if c `elem` (".^$*+?()[]{}|\\" :: String) then "\\" <> T.singleton c else T.singleton c)

-- | The evidence states of the criteria: any with none, or any the map
-- left undecided.
evidenceMap :: Facts -> Answer
evidenceMap facts
  | null stated = CannotTell
  | not (null missing) = No ("No evidence is given for " <> count missing <> " of " <> count stated <> " criteria.")
  | not (null undecided) = CannotTell
  | otherwise = Yes "an answer for each criterion"
  where
    stated = criteriaStates facts
    missing = criteriaIn [NoEvidence] facts
    undecided = criteriaIn [Undecided] facts
    count = T.pack . show . length

-- | No link the checks opened is closed to a reader: no failed or private
-- MS-EVIDENCE check.
linksOpen :: Facts -> Answer
linksOpen facts = case problems of
  [] -> Yes "links that open"
  (first : _) -> No first
  where
    evidence = checksOf facts "MS-EVIDENCE"
    problems = mapMaybe problem evidence
    problem check = case checkStatus check of
      Fail -> Just (checkSubject check <> ": " <> checkDetail check)
      Unverified | checkCode check == Just SignIn -> Just (checkSubject check <> " asks for a sign-in")
      _ -> Nothing

-- | The report links the merged amendment to the proposal, or a pull
-- request of the Fund other than the proposal's own.
amendment :: Facts -> Answer
amendment facts
  | hasAmendmentPull = Yes "the amendment"
  | otherwise = No "The report says the scope changed, but links no amendment to the proposal."
  where
    text = allText facts <> "\n" <> issueText facts
    pulls = [n | [_, n] <- pullGroups text]
    hasAmendmentPull = any (/= proposalPrText facts) pulls

-- | The proposal PR's number, as the text writes it, or @""@ when the
-- review read no proposal.
proposalPrText :: Facts -> Text
proposalPrText facts = case specProposal (contextSpec (factsContext facts)) of
  Just proposal -> T.pack (show (proposalPr proposal))
  Nothing -> ""

-- | The pull request numbers the text names, with their repositories.
pullGroups :: Text -> [[Text]]
pullGroups text = hits pullGroupPattern text
  where
    pullGroupPattern = regex "github\\.com/([\\w.-]+/[\\w.-]+)/pull/(\\d+)"

-- | The groups of every match that captured anything.
hits :: Regex -> Text -> [[Text]]
hits pattern text = filter (any (not . T.null)) (R.allCaptures pattern text)

-- | A build or test command, in the report or the README, or a link to a
-- README section of steps.
testSteps :: Facts -> Answer
testSteps facts
  | Just command <- commandOf (allText facts) = Yes ("a build or test command (" <> command <> ")")
  | Just command <- commandOf (readmeText facts) = Yes ("a build or test command in the README (" <> command <> ")")
  | matches readmeStepsPattern (allText facts) = Yes "a link to a README section of steps"
  | Map.null (factsReadmes facts) && hasReadmeLink facts = CannotTell
  | otherwise = No "No build or test command is given, in the report or the README."
  where
    hasReadmeLink = matches readmeWordPattern . allText

-- | The first build or test command the text holds, in its own words.
commandOf :: Text -> Maybe Text
commandOf = firstMatch commandPattern

commandPattern :: Regex
commandPattern =
  regexI
    ( "\\b(?:dpm|daml)\\s+(?:build|test|sandbox|start)\\b"
        <> "|\\b(?:pnpm|npm|yarn|bun)\\s+(?:build|test|t|run\\s+[\\w:.-]+)\\b"
        <> "|\\bcargo\\s+(?:build|test|run|nextest)\\b"
        <> "|\\bgo\\s+(?:test|build|run)\\b"
        <> "|\\bpython3?\\s+(?:-m\\s+pytest|[\\w/.-]+\\.py)\\b|\\bpytest\\b"
        <> "|\\b(?:mvn|\\./mvnw)\\s+(?:test|verify|package)\\b"
        <> "|\\b(?:gradle|\\./gradlew)\\s+(?:test|build|check)\\b"
    )

-- | A link to a README section of steps.
readmeStepsPattern :: Regex
readmeStepsPattern = regexI "README(?:\\.md)?#[\\w-]*(?:run|quick-?start|getting-started|test|verif|usage|install|build)"

-- | The word README in the text.
readmeWordPattern :: Regex
readmeWordPattern = regexI "\\bREADME\\b"

-- | The versions of Daml, Canton, Daml-LF and the toolchains the report
-- and the README state.
versionsStated :: Facts -> Answer
versionsStated facts
  | null said = No "The report and the README state no Daml SDK, Canton, Daml-LF or toolchain version."
  | otherwise = Yes ("versions (" <> sentenceList said <> ")")
  where
    said = take 3 (statedVersions (allText facts) <> statedVersions (readmeText facts))

-- | The versions the text states, each once.
statedVersions :: Text -> [Text]
statedVersions text = [T.strip v | v <- hits' versionPattern text]
  where
    versionPattern =
      regexI
        ( "\\b(?:Daml\\s+SDK|dpm|SDK)\\s*(?:version\\s*)?v?\\d+\\.\\d+(?:\\.\\d+)?\\b"
            <> "|\\b(?:Canton|Splice)\\s+v?\\d+\\.\\d+(?:\\.\\d+)?\\b"
            <> "|\\b(?:Daml-)?LF\\s*[12]\\.\\d+\\b|\\bLedger API v2\\b|\\bMSRV\\b"
        )
    hits' pattern = mapMaybe headMaybe . hits pattern
    headMaybe (x : _) = Just x
    headMaybe [] = Nothing

-- | The files the report names are in the delivered commit: an MS-FILES
-- failure says which are not.
namedFiles :: Facts -> Answer
namedFiles facts
  | failedOf facts "MS-FILES" = No (maybe "" checkDetail (firstCheckOf (checksOf facts "MS-FILES")))
  | passedOf facts "MS-FILES" = Yes "the files the report names"
  | otherwise = CannotTell

-- | The versions the report names were published: an MS-VERSION failure
-- says which were not, and one pass says what was.
packagePublished :: Facts -> Answer
packagePublished facts
  | failedOf facts "MS-VERSION" = No (maybe "" checkDetail (firstCheckOf (checksOf facts "MS-VERSION")))
  | passedOf facts "MS-VERSION" = Yes "the published package versions"
  | matches registryPagePattern (allText facts) = Yes "a registry page or release"
  | not (null (checksOf facts "MS-VERSION")) = CannotTell
  | otherwise = No "No registry URL or package version is given."

-- | A package page on a registry, or a release page.
registryPagePattern :: Regex
registryPagePattern =
  regexI
    ( "npmjs\\.com/package/|crates\\.io/crates/|pypi\\.org/project/"
        <> "|github\\.com/[\\w.-]+/[\\w.-]+/releases/tag/"
    )

-- | A code fence or a screenshot or video link, which shows a run or its
-- output.
sampleOutput :: Facts -> Answer
sampleOutput facts
  | not (null said) = Yes (sentenceList said)
  | otherwise = No "No sample run, output or screenshot is given."
  where
    text = allText facts
    said =
      [ "a code block" | matches (regex "```") text
      ]
        <> ["a recording" | matches videoPattern text]
        <> ["a screenshot" | matches picturePattern text]

-- | A video link, or a screenshot.
videoPattern :: Regex
videoPattern =
  regexI
    ( "youtube\\.com/watch|youtu\\.be/|vimeo\\.com/|loom\\.com/share|drive\\.google\\.com/file/"
        <> "|github\\.com/user-attachments/assets/|\\.(?:mp4|mov|webm|gif)\\b"
    )

-- | An image, which shows a screenshot.
picturePattern :: Regex
picturePattern = regex "!\\[[^\\]]*\\]\\([^)\\s]*\\)"

-- | Where the tests run, a count, or the test files by name.
testsExplained :: Facts -> Answer
testsExplained facts
  | not (null said) = Yes (sentenceList said)
  | otherwise = No "The report does not say what the tests cover or where they run."
  where
    text = allText facts
    said =
      ["a CI run" | matches ciRunPattern text]
        <> [ "a test count (" <> count <> ")"
           | Just count <- [firstMatch testCountPattern text]
           ]
        <> ["test files by name" | matches testFilePattern text]

-- | A link to a run of a workflow.
ciRunPattern :: Regex
ciRunPattern = regexI "github\\.com/[\\w.-]+/[\\w.-]+/actions/runs/\\d+"

-- | A count of tests.
testCountPattern :: Regex
testCountPattern = regexI "\\b\\d+\\s+(?:tests?|test cases|scenarios|specs)\\b"

-- | A path of a test file, in backticks.
testFilePattern :: Regex
testFilePattern = regexI "`[^`]*(?:\\btests?/|\\.test\\.|_test\\.|\\.spec\\.)[^`]*`"

-- | The README agrees with the code: no failed MS-NAMES check, and no
-- line of a README that says the work is still to come.
docsMatch :: Facts -> Answer
docsMatch facts
  | failedOf facts "MS-NAMES" = No (maybe "" checkDetail (firstCheckOf (checksOf facts "MS-NAMES")))
  | not (null stale) = No ("The README says, on line " <> T.intercalate "; on line " stale <> ", that the work is still to come.")
  | any unverified (checksOf facts "MS-NAMES") = CannotTell
  | otherwise = Yes "a README with no stale status line"
  where
    stale = concatMap staleLines (Map.toList (factsReadmes facts))
    unverified check = checkStatus check == Unverified
    staleLines (_, readme) =
      [ T.pack (show line) <> ": \"" <> T.take 160 lineText <> "\""
      | (line, lineText) <- zip [1 :: Int ..] (T.lines readme)
      , matches staleStatusPattern lineText
      ]

-- | A line that says the work is still to come.
staleStatusPattern :: Regex
staleStatusPattern = regexI "\\b(remaining|todo|not yet|coming soon|wip|work in progress)\\b"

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
  | matches fullPullPattern text || matches shortPullPattern text = Yes "the pull requests"
  | otherwise = No "No pull request is linked."
  where
    text = allText facts

fullPullPattern :: Regex
fullPullPattern = regexI "github\\.com/[\\w.-]+/[\\w.-]+/pull/\\d+"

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

-- | A source next to each usage number the report states.
usageSources :: Facts -> Answer
usageSources facts
  | null claims = CannotTell
  | not (null unsourced) = No (T.pack (show (length unsourced)) <> " usage numbers have no source, for example: " <> T.take 120 (firstOf unsourced))
  | otherwise = Yes "a link next to each usage number found"
  where
    text = allText facts
    claims = [T.strip number | number <- hits' usageNumberPattern text]
    unsourced = [claim | claim <- claims, not (sourcedOn claim)]
    sourcedOn claim = any (lineHasSource claim) (T.lines text)
    lineHasSource claim line = claim `T.isInfixOf` line && matches (regex "https?://") line
    usageNumberPattern = regexI "\\b\\d{1,3}(?:,\\d{3})+\\s*(?:\\$?CC|Canton Coins?)\\b|\\b\\d+(?:\\.\\d+)?\\s*[kKmM]?\\s*CC\\b"
    hits' pattern = mapMaybe headMaybe . hits pattern
    headMaybe (x : _) = Just x
    headMaybe [] = Nothing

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

-- | A pull request into a repository, full.
pullPattern :: Regex
pullPattern = regexI "github\\.com/[\\w.-]+/[\\w.-]+/pull/\\d+"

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


-- | A criterion that names what a program prints.
outputsPattern :: Regex
outputsPattern =
  regexI
    ( "\b(outputs?|reports?|prints?|shows?|displays?|lists?|emits?)\b[^.\n]{0,80}"
        <> "(?:`[^`]+`|\bfields?\b|\bcolumns?\b)"
        <> "|\b(?:fields?|columns?)\b[^.\n]{0,40}\b(?:outputs?|reports?)\b"
    )


-- | The first of a list of texts, or @""@ when there is none: every
-- caller that reads it has just found one.
firstOf :: [Text] -> Text
firstOf (first : _) = first
firstOf [] = ""

-- | The first of a list of checks, or 'Nothing'.
firstCheckOf :: [Check] -> Maybe Check
firstCheckOf (first : _) = Just first
firstCheckOf [] = Nothing

-- | The first of a list, or 'Nothing'.
firstMaybe :: [a] -> Maybe a
firstMaybe (first : _) = Just first
firstMaybe [] = Nothing
