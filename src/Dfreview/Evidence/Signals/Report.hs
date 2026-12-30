-- | The signals that apply to most milestones: a fixed version, an answer
-- for each criterion, links that open, steps to build and test, versions,
-- files, packages, sample output and documentation that matches the code.
module Dfreview.Evidence.Signals.Report
  ( namedVersion
  , evidenceMap
  , linksOpen
  , amendment
  , testSteps
  , versionsStated
  , namedFiles
  , packagePublished
  , sampleOutput
  , testsExplained
  , docsMatch
  ) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (find, groupBy, partition)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Delivered (CitedRef (..), linkCitations, taggedName, treeVersion)
import Dfreview.Checks.Paths (testPath)
import Dfreview.Checks.Repos (isUpstream, upstreamOwners)
import Dfreview.Checks.Url (classifyLink, isWeb, linkPath, linkRepo, sameRepo)
import Dfreview.Checks.Versions (releaseLink, semver)
import Dfreview.Config (fundRepo)
import Dfreview.Evidence.Artifacts (cannotOpen, checksAmendment)
import Dfreview.Evidence.Checklist.Words (Condition (..))
import Dfreview.Evidence.Kinds (sharedNetworks)
import Dfreview.Evidence.Signals.Conditions (condition, namesPublishedVersion)
import Dfreview.Evidence.Signals.Facts
import Dfreview.Markdown (Link (..), codeTexts, links, withoutEndMarks)
import Dfreview.Regex (Regex, allMatches, firstMatch, literal, matches, regex, regexI, regexSource, replaceAll)
import Dfreview.Spec.Draft (Draft (..), proseDrafts)
import Dfreview.Spec.Page (Line (..), classify, lineAt, lineCount, pageOf)
import Dfreview.Spec.Reference (numKey)
import Dfreview.Spec.Title (MilestoneRef (..), milestoneOf)
import Dfreview.Text (cut, firstWithin, plural, sentenceList, upTo)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Evidence (CriterionEvidence (..), CriterionState (..), itemReason, needsEvidence)
import Dfreview.Types.Milestone (Context (..), Criterion (..), CriterionKind (..), Proposal (..), Spec (..), Target (..), contextMergeDay)

-- | Every delivered repository has a fixed version. A repository whose
-- commit the review had to guess, because no version the report names
-- fixes its code, still counts as named when a later comment gives a
-- version for it, the report links a pull request into it, or a full
-- commit hash stands in the same paragraph as its name.
-- A link to it at a branch, such as @main@, is no fixed version, but it
-- is not missing evidence either: such a repository is not listed as
-- missing, and if no other is left the answer is 'Unclear' and names it.
-- For a repository whose MS-REF check failed, linked at a branch or not,
-- the answer gives that check's words, which name what the report cites
-- that the repository does not have. A repository that the report says was
-- merged into another with a fixed version needs none of its own
-- ('mergedInto').
namedVersion :: Facts -> Answer
namedVersion facts
  | null targets && matches packageClaimPattern text = Yes "the package versions"
  | null targets && matches (pullInto "[\\w.-]+/[\\w.-]+") text = Yes "the pull requests, which fix the version"
  | null targets = Unclear "The review read no delivered repository."
  | null unpinned = Yes (sentenceList fixed <> " at the delivered versions")
  | null missing =
      Unclear ("The report links " <> sentenceList unpinned <> " at what may be a branch, and a branch can change.")
  | otherwise = No (T.unwords missing)
  where
    targets = contextTargets (factsContext facts)
    text = allText facts
    fixed = [repo | target <- targets, let repo = targetRepo target, not (targetGuessed target) || namedElsewhere repo]
    unpinned = [repo | repo <- map targetRepo targets, repo `notElem` fixed, not (merged repo)]
    merged repo = any (\other -> matches (mergedInto repo other) text) fixed
    failed = [check | check <- checksOf facts "MS-REF", checkStatus check == Fail, checkSubject check `elem` unpinned]
    unnamed = [repo | repo <- unpinned, repo `notElem` map checkSubject failed, not (linkedAtBranch repo text)]
    missing =
      [ "The report names no tag or full commit that " <> sentenceList unnamed <> " had by the time of the report."
      | not (null unnamed)
      ]
        <> map checkDetail failed
    namedElsewhere repo =
      versionInLater repo (laterText facts)
        || matches (pullInto (literal repo)) text
        || shaBeside repo text

-- | A pull request into a repository that the pattern matches: its
-- address, or @owner/name#N@ on a line that speaks of a merge or a pull
-- request, since GitHub writes an issue the same way.
pullInto :: Text -> Regex
pullInto repo =
  regexI
    ( "github\\.com/"
        <> repo
        <> "/pull/\\d+|^(?=[^\\n]*\\b(?:merg\\w*|pull requests?|PRs?)\\b)[^\\n]*?(?<![\\w/.@-])"
        <> repo
        <> "#\\d+\\b"
    )

-- | Words that say that the first repository was merged into the second,
-- each named with its own owner or with none. The first starts its line or
-- its sentence, also as a link, and only marks and words such as @was@ may
-- stand between it and @merged into@, so a plan to merge it does not count,
-- nor does a part of it that was merged. Each @*+@ keeps a run of marks
-- whole: the row of hyphens under a wide table's head can be split in more
-- ways than PCRE tries before it gives up.
mergedInto :: Text -> Text -> Regex
mergedInto merged other =
  regexI
    ( "(?:^|[.;]\\s)[^\\w\\n]*+(?:the [^\\w\\n]*+)?(?:"
        <> called merged
        <> "`?\\]\\()?(?:\\S*github\\.com/)?"
        <> called merged
        <> "[^\\w\\n.;]+(?:(?:repository|repo|was|is|has been|now)[^\\w\\n.;]+)*merged into (?:the )?[^\\w\\n]*+(?:\\S*github\\.com/)?"
        <> called other
    )
  where
    called repo = let (owner, name) = T.breakOnEnd "/" repo in whole ("(?:" <> literal owner <> "|(?<!/))" <> literal name)

-- | Whether the later comments give a version of the repository: a link
-- to one of its releases or to a file of one, to a commit, or to a tree or
-- file at a commit or a version; or its name and a version, or its name
-- and what stands after a word such as tagged ('taggedName'), read over all
-- of them as one text.
versionInLater :: Text -> Text -> Bool
versionInLater repo later =
  matches pinnedPattern later
    || (namesWhole repo later && (matches versionPattern later || matches taggedName later))
  where
    pinnedPattern =
      regexI
        ( "github\\.com/"
            <> literal repo
            <> "/(?:releases/(?:tag|download)/\\S+|commit/[0-9a-f]{7,40}|(?:tree|blob)/(?:[0-9a-f]{40}|"
            <> treeVersion
            <> "))"
        )
    -- a full stop may end the sentence, but not continue a file name
    versionPattern = regexI "(?<![\\w.@/-])v\\d+\\.\\d+\\.\\d+(?:-[\\w.]+)?(?![\\w-]|\\.\\w)"

-- | Whether the text names the repository or package.
namesWhole :: Text -> Text -> Bool
namesWhole name = matches (regexI (whole (literal name)))

-- | The pattern of a repository's or package's name, also as its clone
-- address ends, but not in a longer name, as acme/sdk in acme/sdk-cli.
whole :: Text -> Text
whole name = "(?<![\\w-])" <> name <> "(?![\\w-]|\\.(?!git\\b)\\w)"

-- | Whether a full commit hash, outside a link, stands in the same
-- paragraph as the repository's name. The code checks read versions from
-- links and tags only, so this is how a hash written in prose is credited.
shaBeside :: Text -> Text -> Bool
shaBeside repo text = any both (T.splitOn "\n\n" text)
  where
    both paragraph = matches shaPattern paragraph && matches (regexI ("\\b" <> literal repo <> "\\b")) paragraph
    -- a full stop may end the sentence, but not continue a file name
    shaPattern = regex "(?<![\\w/.-])[0-9a-f]{40}(?![\\w/-]|\\.\\w)"

-- | Whether the text links the repository at a branch: to a folder, a
-- file, a file's raw or blame view, a commit or the commits at a ref,
-- in a link from which the code checks would try no tag or commit
-- ('linkCitations'). The evidence check is given no list of the
-- repository's branches, so any such ref counts as a branch. A tag not
-- named like a version, such as @m3@, counts as one too; it is not missing
-- evidence either. So does a version of two numbers ('minorVersion').
linkedAtBranch :: Text -> Text -> Bool
linkedAtBranch repo text = any (atBranch . linkUrl) (links text)
  where
    atBranch url = matches atRef url && all (matches minorVersion . citedRefName) (linkCitations url)
    -- the views of code that put a ref right after their name
    atRef = regexI ("^(?:https?://)?(?:www\\.)?github\\.com/" <> literal repo <> "/(?:tree|blob|blame|raw|commit|commits)/\\w")

-- | A version of two numbers, as @v1.2@: the name of a tag, or of a branch
-- that takes the fixes of that version.
minorVersion :: Regex
minorVersion = regex ("^" <> treeVersion <> "(?!\\.)")

-- | The evidence states of the criteria: any with none, or any the map
-- left undecided. A criterion that needs no evidence is not counted, and
-- criteria with the same words, as a deliverable that the acceptance list
-- repeats, count as one.
evidenceMap :: Facts -> Answer
evidenceMap facts
  | null stated = CannotTell
  | not (null missing) = No ("No evidence is given for " <> count missing <> " of " <> count stated <> " criteria.")
  | not (null undecided) = CannotTell
  | otherwise = Yes "an answer for each criterion"
  where
    stated = [one | one <- criteriaStates facts, needsEvidence (criterionEvidenceState one)]
    missing = criteriaIn [NoEvidence] facts
    undecided = criteriaIn [Undecided] facts
    count = T.pack . show . length . nubOrd . wordsOf
    wordsOf states = [criterionText criterion | criterion <- criteriaOf facts, criterionId criterion `elem` map criterionEvidenceItem states]

-- | No link the checks opened is closed to a reader: none is gone, lies in a
-- repository that GitHub does not show or asks for a sign-in, and none names
-- a file or a folder that a guessed commit lacks, where that is no failure
-- ('namedFiles'). A pull request that was closed still opens, and
-- 'Dfreview.Evidence.Signals.Kinds.upstreamPrs' names it. The links that a
-- check says the same of stand together, as many as the item's line has room
-- for, with the others counted.
linksOpen :: Facts -> Answer
linksOpen facts
  | null shut = Yes "links that open"
  | otherwise = No (firstWithin itemReason (map naming [8, 7 .. 2]) (naming 1))
  where
    shut = [check | check <- checksOf facts "MS-EVIDENCE", checkCode check == Just Absent || cannotOpen check]
    causes = [(why, [checkSubject check | check <- shut, checkDetail check == why]) | why <- nubOrd (map checkDetail shut)]
    naming n =
      T.unwords
        [ upTo n (`plural` "more link") addresses <> ": " <> withoutEndMarks why <> "."
        | (why, addresses) <- causes
        ]

-- | The report links an amendment to the proposal that was merged, and none
-- that the review did not find merged, but for one that the report says was
-- closed. Another pull request of the Fund than the proposal's own may be an
-- amendment that the report does not call so, and then code cannot tell.
amendment :: Facts -> Answer
amendment facts
  | merged = Yes "the merged amendment"
  | not (null looked) = No ("The report links an amendment that the review did not find merged" <> judgedBy <> ".")
  | hasOtherPull = CannotTell
  | otherwise = No "The report says the scope changed, but links no amendment to the proposal."
  where
    looked = filter checksAmendment (factsChecks facts)
    -- the check of one closed without a merge passes where the report says so
    merged = all ((== Pass) . checkStatus) looked && any ((/= Just ClosedUnmerged) . checkCode) looked
    -- the issue, or a proposal that nobody merged, is no approved text
    judgedBy
      | isJust (contextMergeDay (factsContext facts)) = ", so the criteria here are those of the approved proposal"
      | otherwise = ""
    text = allText facts <> "\n" <> issueText facts
    pulls = [n | [repo, n] <- pullGroups text, sameRepo repo fundRepo]
    hasOtherPull = any (/= proposalPrText facts) pulls

-- | The proposal PR's number, as the text writes it, or @""@ when the
-- review read no proposal.
proposalPrText :: Facts -> Text
proposalPrText facts = case specProposal (contextSpec (factsContext facts)) of
  Just proposal -> T.pack (show (proposalPr proposal))
  Nothing -> ""

-- | A build or test command, in the report or the README, or a link to a
-- README section of steps. A command is one in the text's own words, or
-- one that only code can hold. Code cannot tell when the steps may be in
-- docs it did not read: a README ('unreadReadme') or a docs site the
-- report links. The reason names the README only when one was read.
testSteps :: Facts -> Answer
testSteps facts
  | Just command <- stepsIn text = Yes ("a build or test command (" <> command <> ")")
  | Just command <- stepsIn (readmeText facts) = Yes ("a build or test command in the README (" <> command <> ")")
  | matches readmeStepsPattern text = Yes "a link to a README section of steps"
  | unreadReadme facts || not (null (docsSites facts)) =
      Unclear "The review found no build or test command, but a README or docs site that it did not read may give one."
  | noReadmeRead facts = No "No build or test command is given in the report."
  | otherwise = No "No build or test command is given, in the report or the README."
  where
    text = allText facts

-- | Whether what a signal looks for may be in a README the review did not
-- read: one the report names when none was read, or one that could not be
-- read.
unreadReadme :: Facts -> Bool
unreadReadme facts = namesUnreadReadme facts || not (null (factsUnreadReadmes facts))

-- | The docs sites and the docs pages of other sites that the report
-- links, by their addresses.
docsSites :: Facts -> [Text]
docsSites facts = filter isDocs (map linkUrl (links (allText facts)))
  where
    isDocs url = any (`matches` url) [docsSitePattern, docsPathPattern]

-- | The versions of Daml, Canton, Daml-LF and the toolchains the report
-- and the README state. Daml code, which a report names by Daml, a DAR or
-- dpm, needs a Daml SDK, Canton or Daml-LF version, so a toolchain's alone
-- does not answer for it, even where the report links a docs site or the
-- README names a guide for contributors. Code cannot tell when they may be
-- in docs it did not read that can hold the delivery's versions, which no
-- site of the network's own does: a README ('unreadReadme'), such a guide, a
-- docs site the report links, or a compatibility document it names. Nor can
-- it tell whether a change to the platform itself has versions to state. The
-- reason names the README only when one was read.
versionsStated :: Facts -> Answer
versionsStated facts
  | not (null said) = Yes ("versions (" <> sentenceList said <> ")")
  | unreadReadme facts || any ownDocs (allMatches compatibilityPattern text) || changesPlatform facts = CannotTell
  | not (null tools) = No ("No Daml SDK, Canton or Daml-LF version is stated, only " <> sentenceList tools <> ".")
  | any ownDocs (docsSites facts) || matches contributorGuidePattern readme = CannotTell
  | noReadmeRead facts = No "The report states no Daml SDK, Canton, Daml-LF or toolchain version."
  | otherwise = No "The report and the README state no Daml SDK, Canton, Daml-LF or toolchain version."
  where
    text = allText facts
    readme = readmeText facts
    -- a version in bold, in backticks or in the cells of a table reads as
    -- one without the marks: "Rust **1.88**" and "| Rust | 1.88 |" are Rust 1.88
    texts = map (T.replace "|" " " . withoutMarks) [text, readme]
    -- each version once, on one line where the text wraps it
    versionsBy pattern = nubOrd [T.unwords (T.words version) | source <- texts, version <- allMatches pattern source]
    tools = take 3 (versionsBy toolchainPattern)
    said = take 3 (versionsBy platformVersionPattern <> [tool | not (matches damlCodePattern text), tool <- tools])

-- | The address or path of a compatibility document, as
-- @docs/compatibility.md@ or @COMPATIBILITY.md@, or of a section such as
-- @#v2-release-compatibility@.
compatibilityPattern :: Regex
compatibilityPattern = regexI "[\\w.:/#-]*[/#][\\w.-]*compatibility[\\w.-]*|\\b[\\w-]*compatibility[\\w-]*\\.md\\b"

-- | A guide for contributors by its file, as @docs/CONTRIBUTING.md@ or
-- @development-guide.md@, on a line that speaks of development, the set-up or
-- the build, where versions may stand; "Pull requests are welcome, see
-- CONTRIBUTING.md" names the rules for a pull request. A proposal to the Fund,
-- whose file may be named @development-fund-acme.md@, is no such guide.
contributorGuidePattern :: Regex
contributorGuidePattern =
  regexI
    ( "^(?=[^\\n]*\\b(?:develop\\w*|set-?up|prerequisites?|requirements?|toolchains?|build(?:ing)?)\\b)"
        <> "[^\\n]*\\b(?:contributing|development)(?:[_-]guide)?\\.md\\b"
    )

-- | Whether the delivery changes the platform itself: every repository the
-- report links, the Fund's own left out, has the name of Canton's, Splice's
-- or Daml's, and one is of the network's own organizations. Another may be a
-- mirror of it. A report that names a package delivers more than that.
changesPlatform :: Facts -> Bool
changesPlatform facts =
  any (isUpstream upstreamOwners) repos
    && all (matches platformRepoPattern) repos
    && not (matches packageClaimPattern text)
  where
    text = allText facts
    repos = filter (not . sameRepo fundRepo) (mapMaybe (linkRepo . classifyLink . linkUrl) (links text))

-- | A repository with the name of Canton's, Splice's or Daml's.
platformRepoPattern :: Regex
platformRepoPattern = regexI "/(?:canton|splice|daml)$"

-- | The words by which a report names Daml code: Daml, a DAR or dpm.
damlCodePattern :: Regex
damlCodePattern = regexI "\\b(?:Daml|DARs?|dpm)\\b"

-- | A version of the Daml SDK, dpm, Canton, Splice or Daml-LF, or the words
-- Ledger API v2. A package whose name ends in one of theirs after a
-- hyphen, as "acme-daml v1.0", or in SDK after its scope, as
-- @\@acme\/sdk 0.4.0@, states none.
platformVersionPattern :: Regex
platformVersionPattern =
  regexI
    ( "(?<![\\w.@-])(?:(?:Daml(?:[\\s-]+SDK)?|dpm|(?<!/)SDK(?:-version)?|Canton|Splice)"
        <> beforeNumber
        <> "\\d+\\.\\d+(?:\\.\\d+)?|(?:Daml-)?LF"
        <> beforeNumber
        <> "[12]\\.\\d+)\\b|\\bLedger API v2\\b"
    )

-- | A version of Node, Java, Python, Go or Rust, or the word MSRV, which is
-- the least Rust version. The case of the tool's name counts, so
-- "the participant node 12" and "we go 1.5 times faster" state none.
toolchainPattern :: Regex
toolchainPattern = regex ("\\b(?:" <> T.intercalate "|" ("MSRV" : versioned) <> ")\\b")
  where
    versioned = [name <> beforeNumber <> number | (name, number) <- tools]
    tools =
      [ ("Node(?:\\.js|JS)?", "\\d{2}(?:\\.\\d+){0,2}")
      , ("(?:Java|(?:Open)?JDK)", "[12]\\d(?:\\.\\d+){0,2}")
      , ("Python", "3(?:\\.\\d+){1,2}")
      , ("(?:Go|Rust)", "1(?:\\.\\d+){1,2}")
      ]

-- | What may stand between a name and the number of its version: the word
-- version, a colon, @>@ or @>=@, and a v.
beforeNumber :: Text
beforeNumber = "\\s*(?:version\\s*)?(?::\\s*)?(?:>=?\\s*)?v?"

-- | The files the report names are in the delivered commit: an MS-FILES
-- check that found some absent says which are not. At a guessed commit that
-- is no failure, but the files are asked for all the same.
namedFiles :: Facts -> Answer
namedFiles facts
  | Just gone <- find ((== Just Absent) . checkCode) (checksOf facts "MS-FILES") = No (checkDetail gone)
  | passedOf facts "MS-FILES" = Yes "the files the report names"
  | otherwise = CannotTell

-- | The versions the report names and the milestone promises were
-- published: an MS-VERSION failure says which were not, and one pass says
-- what was. Only the failure of a package the criteria name counts. When
-- they name none of the packages, any may be theirs, so a failure counts
-- where no other version passed and the report links no release. A release
-- counts without a check, and so does a package's page where the report gives
-- any version, since code does not tell whose it is. Where the checks decided
-- nothing, the answer gives the words of one, of a package the criteria name
-- if there is one. With no check, it says which of a registry URL and a
-- version the report leaves out, or that the review did not look the package
-- up when it gives both. A page alone is left undecided where the criteria
-- promise a version: the ask would stop the review there, and the page shows
-- the versions.
packagePublished :: Facts -> Answer
packagePublished facts
  | Just why <- failureAmong promised = No why
  | passedOf facts "MS-VERSION" = Yes "the published package versions"
  | null promised, not released, Just why <- failureAmong checks = No why
  | released || (onPage && (hasVersion || matches anyVersionPattern text)) = Yes "a registry page or release"
  | Just undecided <- listToMaybe (promised <> checks) = Unclear (checkDetail undecided)
  | onPage && condition CondCriteriaPromiseVersion facts = Unclear noVersion
  | otherwise = case (onPage || not (null addresses), hasVersion) of
      (False, False) -> No "No registry URL or package version is given."
      (False, True) -> No "A package version is given, but no registry URL."
      (True, False) -> No noVersion
      (True, True) -> Unclear "A registry URL and a package version are given, but the review did not look the package up."
  where
    text = allText facts
    released = matches releasePattern text
    onPage = matches packagePagePattern text
    noVersion = "A registry URL is given, but no package version."
    checks = checksOf facts "MS-VERSION"
    promised = [check | check <- checks, Just package <- [checkPackage check], namesWhole package (criteriaText facts)]
    addresses = allMatches registryAddressPattern text
    -- 'namesPublishedVersion' reads a version before the word only with its v
    hasVersion =
      namesPublishedVersion (replaceAll semver "v$1" (replaceAll shortNumberPattern "a number" text))
        || matches installedVersionPattern text
        || any (matches versionTagPattern) addresses

-- | The page of a package on a registry or on GitHub.
packagePagePattern :: Regex
packagePagePattern = regexI (registryPages <> "|github\\.com/(?:[\\w.-]+/[\\w.-]+/pkgs|(?:orgs|users)/[\\w.-]+/packages)/")

-- | Any version: one of three parts, or of two after a v or the word version.
anyVersionPattern :: Regex
anyVersionPattern = regexI (regexSource semver <> "|\\bv(?:ersion\\s+)?\\d+\\.\\d+")

-- | A release on GitHub, by its page, one of its files or the tree of its tag.
releasePattern :: Regex
releasePattern = regexI (regexSource releaseLink <> "|github\\.com/[\\w.-]+/[\\w.-]+/tree/" <> treeVersion)

-- | An address on an OCI or a container registry, as a dpm component is
-- installed from.
registryAddressPattern :: Regex
registryAddressPattern = regexI "(?:oci:/|(?:ghcr|docker)\\.io|hub\\.docker\\.com)/\\S*"

-- | A version as the tag of such an address, @:1.2.0@ and not @:latest@.
versionTagPattern :: Regex
versionTagPattern = regex ":v?\\d+\\.\\d+"

-- | The version in an install line, as in "npm install acme\@1.2.3", "pip
-- install acme==1.2.0" or "helm install acme --version 1.2.0".
installedVersionPattern :: Regex
installedVersionPattern = regex "(?:\\w@|==|--version[ =])v?\\d+\\.\\d+"

-- | A number of two parts with no v before it, as in "98.75 percent". EC-04
-- asks for the exact version, which has three.
shortNumberPattern :: Regex
shortNumberPattern = regex "(?<![\\w.])\\d+\\.\\d+\\b(?!\\.\\d)"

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

-- | Where the tests run, a count, or the tests by the path of a file, a
-- folder or a script, in code, in the words of a link or in its address.
testsExplained :: Facts -> Answer
testsExplained facts
  | not (null said) = Yes (sentenceList said)
  | otherwise = No "The report links no CI run, gives no count of its tests and names no test file."
  where
    text = allText facts
    said =
      ["a CI run" | matches ciRunPattern text]
        <> [ "a test count (" <> count <> ")"
           | Just count <- [firstMatch testCountPattern text]
           ]
        <> ["test files by name" | any (matches testFilePattern) (codeTexts text <> concatMap placesIn (links text))]
    -- a bare address has no words of its own, words with a blank, as "Build/test
    -- instructions", name no file, and those of a link into a repository may be
    -- the name of a CI job, while its address tells the file; the slash before a
    -- path makes a folder at the root read as one below another does
    placesIn Link{linkUrl = url, linkLabel = label} =
      [label | isNothing (linkRepo kind), not (isWeb label || T.any (== ' ') label)]
        <> ["/" <> path | Just path <- [linkPath kind]]
      where
        kind = classifyLink url

-- | A count of tests.
testCountPattern :: Regex
testCountPattern = regexI "\\b\\d+\\s+(?:tests?|test cases|scenarios|specs)\\b"

-- | A path of a test file, of a folder of tests or of a test script.
testFilePattern :: Regex
testFilePattern =
  regexI
    ( regexSource testPath
        <> "|/tests?(?![\\w.-])"
        <> "|(?:\\b|_)tests?\\.sh\\b"
        <> "|(?<![\\w.-])tests?[-_][\\w.-]*\\.sh\\b"
    )

-- | The README agrees with the code: no sentence of a README that says a
-- release or a milestone is still to come, and no failed MS-NAMES
-- check. The reason gives all that is wrong: first the README's sentence,
-- with its line and quote, and with its repository when several READMEs
-- were read, then a pointer to the failed checks, which the comment lists
-- as findings of their own. Names the docs give and the code does not
-- read are told apart from names the tests need and the docs leave out.
-- Code cannot tell when a check of the names is unverified, or when it
-- read no README and checked no names.
docsMatch :: Facts -> Answer
docsMatch facts
  | not (null wrong) = No (T.unwords wrong)
  | any unverified names = CannotTell
  | noReadmeRead facts && null names = CannotTell
  | otherwise = Yes "a README with no stale status line"
  where
    wrong =
      [staleSaid repo stale | (repo, readme) <- Map.toList readmes, let stale = staleLines readme, not (null stale)]
        <> ["The docs and the code do not agree on environment variable names; " <> see unlike | not (null unlike)]
        <> ["The README and the report leave out environment variables the tests need; " <> see leftOut | not (null leftOut)]
    staleSaid repo stale = "The README" <> ofRepo repo <> " still says the work is to come, on line " <> T.intercalate "; on line " stale <> "."
    -- one README alone needs no name
    ofRepo repo = if Map.size readmes > 1 then " of " <> repo else ""
    readmes = factsReadmes facts
    see failed = "see " <> plural (length failed) "MS-NAMES finding" <> "."
    names = checksOf facts "MS-NAMES"
    (leftOut, unlike) = partition ((== Just Undocumented) . checkCode) (filter ((== Fail) . checkStatus) names)
    unverified = (== Unverified) . checkStatus
    staleLines readme =
      [ T.pack (show line) <> ": \"" <> cut 160 sentence <> "\""
      | (line, sentence) <- readmeSentences readme
      , matches staleStatusPattern sentence
      , matches releaseWordsPattern sentence
      , not (onOtherMilestone sentence)
      ]
    -- "Milestone 2 is not yet started." is right in a review of milestone 1
    onOtherMilestone sentence = case (refNumber (milestoneOf sentence), specMilestone (contextSpec (factsContext facts))) of
      (Just named, Just reviewed) -> numKey named /= numKey reviewed
      _ -> False

-- | Each sentence of a README as a reader sees it, with the line it starts
-- on, its lines told apart by "Dfreview.Spec.Page" and its sentences by
-- 'proseDrafts'. A paragraph or a list item is read with the lines it
-- wraps onto as one text, without the marks of a quote, so that a sentence
-- wrapped over lines is read whole. A heading and a line of a table are
-- each read alone. Fenced code and what a reader does not see are not
-- read.
readmeSentences :: Text -> [(Int, Text)]
readmeSentences readme =
  -- no criterion is made of these drafts, so nothing reads their kind
  [ (draftLine sentence, draftText sentence)
  | block <- groupBy goesOn [1 .. lineCount page]
  , sentence <- proseDrafts Acceptance [(n, lineAt page n) | n <- block]
  ]
  where
    page = pageOf (T.unlines (map unquote (T.lines readme)))
    unquote line = maybe line T.stripStart (T.stripPrefix ">" (T.stripStart line))
    -- whether a line goes on with the paragraph or the list item that the
    -- first line starts
    goesOn first n = case (lineKind first, lineKind n) of
      (Bullet _, Words) -> True
      (Words, Words) -> True
      _ -> False
    -- a heading's underline, for which 'classify' has no kind, holds no words
    lineKind n
      | T.all (`elem` ("=-" :: String)) (T.strip (lineAt page n)) = Blank
      | otherwise = classify page n

-- | Words that say the work is still to come. "Unreleased" does so of the
-- word before it, as in "0.1.x (unreleased)", and not as the heading of a
-- changelog, the name of its section or in the address of a link to it.
staleStatusPattern :: Regex
staleStatusPattern = regexI "\\b(remaining|todo|not yet|coming soon|wip|work in progress)\\b|\\w[^\\w#]+unreleased\\b(?!\\W*section\\b)"

-- | A release or a milestone, or where a release goes. Only a sentence that
-- names one is read as stale: words on work still to come may be about
-- other work, as "assets that have not yet published V2 interfaces", and
-- code cannot tell such a sentence from one about the delivery, as "The
-- withdraw flow is not yet implemented.", which is not read either.
releaseWordsPattern :: Regex
releaseWordsPattern = regexI ("\\b((?:un)?release\\w*|crates\\.io|npm|pypi|milestone|" <> sharedNetworks <> ")\\b")
