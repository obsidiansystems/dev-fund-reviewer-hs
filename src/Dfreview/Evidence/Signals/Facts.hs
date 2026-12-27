-- | What the evidence signals read, and the small helpers and patterns that
-- several of them share. Nothing here reads the network.
module Dfreview.Evidence.Signals.Facts
  ( Facts (..)
  , factsOf
  , Answer (..)
  , reportText
  , laterText
  , allText
  , allComments
  , criteriaOf
  , criteriaTexts
  , criteriaMarkdown
  , criteriaText
  , readmeText
  , issueText
  , checksOf
  , failureOf
  , failureAmong
  , passedOf
  , kindsOfFacts
  , criteriaStates
  , criteriaIn
  , mappingsOf
  , claimsOf
  , citedTextOf
  , packageClaimPattern
  , registryHosts
  , registryPages
  , pullGroups
  , hits
  , stepsIn
  , readmeStepsPattern
  , noReadmeRead
  , namesUnreadReadme
  , docsSitePattern
  , ownDocs
  , networkSiteHosts
  , codeHosts
  , addressOn
  , docsPathPattern
  , videoPattern
  , picturePattern
  , ciRunPattern
  , pullPattern
  , withoutMarks
  , firstOf
  , firstMaybe
  ) where

import Control.Applicative ((<|>))
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Report (ownWords)
import Dfreview.Evidence.Artifacts (citedLines)
import Dfreview.Evidence.Checklist.Words (Kind)
import Dfreview.Evidence.Kinds (packageAtVersion)
import Dfreview.Markdown (codeTexts, visible)
import Dfreview.Regex (Regex, firstMatch, matches, regex, regexI)
import Dfreview.Regex qualified as R
import Dfreview.Types.Check (Check (..), Status (..))
import Dfreview.Types.Claim (VerifiedClaim (..))
import Dfreview.Types.Evidence (CriterionEvidence (..), CriterionState (..), EvidenceMap (..), Mapping (..))
import Dfreview.Types.Milestone (Context (..), Criterion (..), IssueRef (..), ReportComment (..), Spec (..))

-- | What the signals read. The report's own words, the code checks, the
-- delivered commits, the READMEs of the delivered repositories, and the
-- evidence states the map gave the criteria.
data Facts = Facts
  { factsContext :: Context
  , factsChecks :: [Check]
  , factsReadmes :: Map Text Text
  -- ^ Each delivered repository's README, by @owner/name@; a repository
  -- with none, or one that could not be read, is absent from the map.
  , factsUnreadReadmes :: [Text]
  -- ^ The delivered repositories whose README could not be read.
  , factsCriteria :: [CriterionEvidence]
  , factsKinds :: Set Kind
  , factsMap :: Maybe EvidenceMap
  }

-- | The facts of a review, before the map's evidence states are read into
-- them: no criterion is decided and no README is given. The comments and
-- the issue body are what a reader sees of them.
factsOf :: Context -> [Check] -> Facts
factsOf context checks =
  Facts
    { factsContext = visibleContext context
    , factsChecks = checks
    , factsReadmes = Map.empty
    , factsUnreadReadmes = []
    , factsCriteria = []
    , factsKinds = Set.empty
    , factsMap = Nothing
    }

-- | The context without the hidden text of its comments and of the issue
-- body, their line numbers kept.
visibleContext :: Context -> Context
visibleContext context =
  context
    { contextIssue = issue{issueRefBody = visible (issueRefBody issue)}
    , contextDelivery = map visibleComment (contextDelivery context)
    , contextLater = map visibleComment (contextLater context)
    }
  where
    issue = contextIssue context
    visibleComment comment = comment{reportBody = visible (reportBody comment)}

-- | What one signal said.
data Answer
  = -- | The report gives what the item asks, and what it gives.
    Yes Text
  | -- | The report does not give it, and why.
    No Text
  | -- | Code cannot tell from what it read, and what is unclear.
    Unclear Text
  | -- | Code cannot tell, and the comment does not list the item then.
    CannotTell
  deriving stock (Eq, Show)

-- | What the text of the delivery report says, quotes left out.
reportText :: Facts -> Text
reportText = ownWords . contextDelivery . factsContext

-- | What the grantee's later comments say.
laterText :: Facts -> Text
laterText = ownWords . contextLater . factsContext

-- | The report's text and the later comments', which the signals read
-- together.
allText :: Facts -> Text
allText facts = T.intercalate "\n" [reportText facts, laterText facts]

-- | The comments of the report, then the grantee's later ones.
allComments :: Facts -> [ReportComment]
allComments facts = contextDelivery context <> contextLater context
  where
    context = factsContext facts

-- | The milestone's criteria.
criteriaOf :: Facts -> [Criterion]
criteriaOf = specCriteria . contextSpec . factsContext

-- | Each criterion's own words.
criteriaTexts :: Facts -> [Text]
criteriaTexts = map criterionText . criteriaOf

-- | Each criterion's Markdown, where code keeps its backticks and a link
-- its address.
criteriaMarkdown :: Facts -> [Text]
criteriaMarkdown = mapMaybe criterionRaw . criteriaOf

-- | The criteria's own words, as one text.
criteriaText :: Facts -> Text
criteriaText facts = T.intercalate "\n" (criteriaTexts facts)

-- | The READMEs, as one text, hidden text left out.
readmeText :: Facts -> Text
readmeText facts = T.intercalate "\n\n" (map visible (Map.elems (factsReadmes facts)))

-- | The checks of one rule.
checksOf :: Facts -> Text -> [Check]
checksOf facts rule = filter ((== rule) . checkRule) (factsChecks facts)

-- | Why a rule failed, in the words of its first failed check. A check that
-- passed may stand before it.
failureOf :: Facts -> Text -> Maybe Text
failureOf facts rule = failureAmong (checksOf facts rule)

-- | The words of the first of these checks that failed, if one did.
failureAmong :: [Check] -> Maybe Text
failureAmong checks = checkDetail <$> find ((== Fail) . checkStatus) checks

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

-- | The issue body, which the payment conditions read for the schedule.
issueText :: Facts -> Text
issueText facts = issueRefBody (contextIssue (factsContext facts))

-- | A package version the report claims, in backticks or a registry page.
packageClaimPattern :: Regex
packageClaimPattern = regexI (packageAtVersion <> "|" <> registryPages)

-- | The hosts of npm, crates.io, PyPI, NuGet and Maven Central.
registryHosts :: Text
registryHosts =
  "npmjs\\.com|crates\\.io|pypi\\.org|nuget\\.org|central\\.sonatype\\.com"
    <> "|repo1\\.maven\\.org|repo\\.maven\\.apache\\.org"

-- | A package's page on one of these registries.
registryPages :: Text
registryPages = "(?:" <> registryHosts <> ")/(?:package|crates|project|packages|artifact|maven2)/"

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
citedTextOf facts claim = citedLines (factsContext facts) (claimInput claim)

-- | The pull request numbers the text names, with their repositories.
pullGroups :: Text -> [[Text]]
pullGroups text = hits pullGroupPattern text
  where
    pullGroupPattern = regex "github\\.com/([\\w.-]+/[\\w.-]+)/pull/(\\d+)"

-- | The groups of every match that captured anything.
hits :: Regex -> Text -> [[Text]]
hits pattern text = filter (any (not . T.null)) (R.allCaptures pattern text)

-- | The first build or test command the text holds, in its own words.
commandOf :: Text -> Maybe Text
commandOf = firstMatch commandPattern

-- | The first command of 'codeCommandPattern' in a code span or a code
-- block of the text, where its words cannot be those of a sentence.
codeCommandOf :: Text -> Maybe Text
codeCommandOf text = firstMaybe (mapMaybe (firstMatch codeCommandPattern) (codeTexts text))

-- | The first build or test command of the text: one in its own words, or
-- else one that only code can hold.
stepsIn :: Text -> Maybe Text
stepsIn text = commandOf text <|> codeCommandOf text

-- | A build or test command in the case in which it is typed, so the title
-- "Daml build" of a table row is none. A script of a package counts when
-- one part of its name is build or test, as in @pnpm daml:build@.
commandPattern :: Regex
commandPattern =
  regex
    ( "\\b(?:dpm|daml)\\s+(?:build|test|sandbox|start)\\b"
        <> "|\\b(?:pnpm|npm|yarn|bun)\\s+(?:-r\\s+|--filter\\s+\\S+\\s+)?(?:(?:[\\w.-]+:)*(?:build|test)(?::[\\w.-]+)*|t|run\\s+[\\w:.-]+)\\b"
        <> "|\\bdeno\\s+(?:test|run|task\\s+[\\w:.-]+)\\b"
        <> "|\\bcargo\\s+(?:build|test|run|nextest)\\b"
        <> "|\\bgo\\s+(?:test|build|run)\\b"
        <> "|\\bpython3?\\s+(?:-m\\s+pytest|[\\w/.-]+\\.py)\\b|\\bpytest\\b"
        <> "|\\b(?:mvn|\\./mvnw)\\s+(?:test|verify|package)\\b"
        <> "|\\b(?:gradle|\\./gradlew)\\s+(?:test|build|check)\\b"
        <> "|\\b(?:dotnet|cabal)\\s+(?:build|test|run)\\b|\\bcmake\\s+--build\\b|\\bctest\\b"
    )

-- | A make or sbt target, a tool that npx runs to build or test, forge
-- test, a shell script, or docker compose starting the services. Docker
-- compose counts only where a line of code starts with it, so that a line
-- naming it many times is read once; "cd app && docker compose up" does
-- not count. Nix counts where it builds, runs or checks a flake.
codeCommandPattern :: Regex
codeCommandPattern =
  regexI
    ( "\\bmake\\s+(?:test|build|check|run|e2e)\\b|\\bsbt\\s+(?:test|run|compile|assembly)\\b"
        <> "|\\bnpx\\s+[\\w@/.-]+\\s+(?:test|build|run|compile)\\b|\\bforge\\s+test\\b|\\./scripts?/[\\w.-]+\\.sh\\b|\\bbash\\s+[\\w/.-]+\\.sh\\b"
        <> "|\\bnix(?:-build|\\s+(?:build|run|flake\\s+check))\\b"
        <> "|^[ \\t]*(?:\\$[ \\t]*)?docker[- ]compose\\b.*?\\bup\\b"
    )

-- | A link to a README section of steps.
readmeStepsPattern :: Regex
readmeStepsPattern = regexI "README(?:\\.md)?#[\\w-]*(?:run|quick-?start|getting-started|test|verif|usage|install|build)"

-- | Whether the review read no README.
noReadmeRead :: Facts -> Bool
noReadmeRead = Map.null . factsReadmes

-- | Whether the report names a README where the review read none.
namesUnreadReadme :: Facts -> Bool
namesUnreadReadme facts = noReadmeRead facts && matches readmeWordPattern (allText facts)

-- | The word README in the text.
readmeWordPattern :: Regex
readmeWordPattern = regexI "\\bREADMEs?\\b"

-- | A docs site's address, up to its path, wherever it stands in a text. A
-- Google document is no docs site.
docsSitePattern :: Regex
docsSitePattern =
  regexI
    ( "https?://(?!docs\\.google\\.com)(?:docs\\.[\\w.-]+"
        <> "|[\\w.-]+\\.(?:github\\.io|gitbook\\.io|readthedocs\\.io|mintlify\\.\\w+))\\b"
    )

-- | Whether an address of docs may be the delivery's: it is on none of the
-- network's own sites.
ownDocs :: Text -> Bool
ownDocs = not . matches networkSitePattern

-- | An address on a site of the Fund's or the network's own, Digital
-- Asset's and Daml's among them, whose docs are never a delivery's.
networkSitePattern :: Regex
networkSitePattern = addressOn (networkSiteHosts <> "|digitalasset\\.com|daml\\.com")

-- | The hosts of the Fund's and the network's own sites.
networkSiteHosts :: Text
networkSiteHosts = "canton\\.foundation|canton\\.network|sync\\.global"

-- | The hosts of code, the one GitHub serves raw files from among them.
codeHosts :: Text
codeHosts = "github\\.com|githubusercontent\\.com|gitlab\\.com"

-- | A web address on one of these hosts, or on a host below one of them.
addressOn :: Text -> Regex
addressOn hosts = regexI ("^https?://(?:[\\w-]+\\.)*(?:" <> hosts <> ")\\b")

-- | A site's docs page by its path: the site's first path segment holds
-- docs or documentation at the end of a word, as @/docs@, @/api-docs@ or
-- @/docs-v2@. On a host of code that segment is an owner's name.
docsPathPattern :: Regex
docsPathPattern = regexI ("https?://(?!(?:[\\w-]+\\.)*(?:" <> codeHosts <> ")\\b)[\\w.-]+/[\\w-]*(?:docs|documentation)\\b")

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

-- | A link to a run of a workflow.
ciRunPattern :: Regex
ciRunPattern = regexI "github\\.com/[\\w.-]+/[\\w.-]+/actions/runs/\\d+"

-- | A pull request into a repository, full.
pullPattern :: Regex
pullPattern = regexI "github\\.com/[\\w.-]+/[\\w.-]+/pull/\\d+"

-- | The text without the marks of bold and of code, so that a number in
-- them reads as one without: "Rust **1.88**" is Rust 1.88.
withoutMarks :: Text -> Text
withoutMarks = T.filter (\c -> c /= '*' && c /= '`')

-- | The first of a list of texts, or @""@ when there is none: every
-- caller that reads it has just found one.
firstOf :: [Text] -> Text
firstOf (first : _) = first
firstOf [] = ""

-- | The first of a list, or 'Nothing'.
firstMaybe :: [a] -> Maybe a
firstMaybe (first : _) = Just first
firstMaybe [] = Nothing
