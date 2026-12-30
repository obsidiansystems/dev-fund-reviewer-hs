-- | The artifacts a line of a delivery report points at: what a reviewer
-- can open. The model names, for each criterion, where the report gives
-- its evidence; this module decides whether those lines hold what the
-- named status says. Nothing reads the network here: what the code checks
-- found about each artifact is already in @checks.json@, and this module
-- reads only that.
module Dfreview.Evidence.Artifacts
  ( -- * Artifacts in a text
    Artifact (..)
  , ArtifactKind (..)
  , artifactKindWord
  , artifactsIn
  , showsTestLog
  , updatePattern

    -- * What the checks found about one
  , ArtifactState (..)
  , stateOf
  , cannotOpen
  , checksAmendment

    -- * The code's reading of the model's map
  , judgeMapping
  , judgeDrop
  , citedLines
  , citedClaims
  , deadEvidence

    -- * What the report's words say
  , saysPrivate
  , offersOnRequest
  , saysDeferred
  , saysChanged
  ) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Paths (candidatePaths, knownExtensions, libraryName, pathLabels, sharedEnding)
import Dfreview.Checks.Url (LinkKind (..), bareUrlPattern, classifyLink, isWeb, normaliseUrl, sameRepo, shortPulls)
import Dfreview.Config (fundRepo)
import Dfreview.Evidence.Checklist (ChecklistItem (..))
import Dfreview.Evidence.Checklist.Words (Signal (..))
import Dfreview.Markdown (Link (..), Outline (..), codeSpans, codeTexts, linesOutsideCode, links, outline, ownText, visible, withoutEndMarks)
import Dfreview.Regex (Regex, captures, literal, located, matches, regex, regexI, regexSource, replaceAll)
import Dfreview.Regex qualified as R
import Dfreview.Sandbox.Output.Counts (testCounts)
import Dfreview.Text (sentenceList)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..), checkWithId, countedTests)
import Dfreview.Types.Claim (ClaimInput (..), VerifiedClaim (..), claimType, isReportText)
import Dfreview.Types.Evidence (MapStatus (..), Mapping (..))
import Dfreview.Types.Milestone (Context (..), IssueRef (..), ReportComment (..), commentWithId, contextRepos)
import Text.Read (readMaybe)

-- | What a reviewer can open.
data ArtifactKind
  = -- | An address, or the Fund's own issue a bare @#12@ names.
    KindUrl
  | -- | A file path at the delivered commit, in backticks.
    KindPath
  | -- | A package version, @name@1.2.3.
    KindPackage
  | -- | A pull request, @owner/repo#N@.
    KindPull
  | -- | An update ID, @1220…@, of a transaction on a network.
    KindUpdate
  | -- | A party ID, @name::1220…@.
    KindParty
  | -- | A commit the report pins a repository to.
    KindPin
  | -- | A test run's output, pasted or linked.
    KindLog
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The kind in words, for a refusal that says what the cited lines hold.
artifactKindWord :: ArtifactKind -> Text
artifactKindWord = \case
  KindUrl -> "a link"
  KindPath -> "a file path"
  KindPackage -> "a package version"
  KindPull -> "a pull request"
  KindUpdate -> "an update ID"
  KindParty -> "a party ID"
  KindPin -> "a commit"
  KindLog -> "a test log"

-- | One artifact, as the text names it.
data Artifact = Artifact
  { artifactKind :: ArtifactKind
  , artifactRef :: Text
  }
  deriving stock (Eq, Ord, Show)

-- | A link to a pull request of the Fund: the proposal or an amendment,
-- not evidence of the delivery.
fundPullPattern :: Regex
fundPullPattern = regexI "https://github\\.com/canton-foundation/canton-dev-fund/pulls?/\\d+"

-- | The backticked paths a reviewer can open: a file whose name ends in
-- an extension of source or documents, taken whole so that package.json
-- is not read as package.js, a file known by its name, such as LICENSE or
-- LICENSE-MIT, or a folder with its trailing slash. A folder with none
-- counts below a usual folder of a repository's root, as pkg/crypto: any
-- other name with a slash, as acme/sdk, may be a repository's.
pathPattern :: Regex
pathPattern =
  regex ("`(" <> start <> file <> ")|`(" <> start <> "(?:" <> oneOf [folder, namedFile, belowRoot] <> "))`")
  where
    start = "(?:\\.{0,2}/)?"
    file = "(?:[\\w@.-]+/)*[\\w@.-]+\\.(?i:" <> oneOf knownExtensions <> ")\\w*"
    folder = "(?:[\\w@.-]+/)+"
    namedFile = "(?:[\\w@.-]+/)*(?:" <> oneOf filesWithNoEnding <> ")(?:[.-][\\w.-]+)?"
    belowRoot = "(?:" <> oneOf rootFolders <> ")(?:/[\\w@.-]+)+"
    oneOf = T.intercalate "|"

-- | The files that repositories keep under a name with no ending.
filesWithNoEnding :: [Text]
filesWithNoEnding = ["LICENSE", "LICENCE", "COPYING", "README", "Dockerfile", "Makefile"]

-- | The usual folders of a repository's root.
rootFolders :: [Text]
rootFolders =
  [ "apps"
  , "cmd"
  , "contracts"
  , "crates"
  , "daml"
  , "demos"
  , "docs"
  , "examples"
  , "internal"
  , "lib"
  , "libs"
  , "packages"
  , "pkg"
  , "scripts"
  , "services"
  , "src"
  , "test"
  , "tests"
  ]

-- | A path that names no file or folder a reviewer opens: a package name
-- with a version, an address with a dot in its host, the ending of many
-- files' names.
notAPath :: Regex
notAPath = regexI ("[\\w.-]+\\.(?:com|io|org|net|dev|xyz)/|@[\\w-]+$|" <> regexSource sharedEnding)

-- | A package version in backticks: @npm name@1.2.3@, @crate name@1.2.3@,
-- or @name@1.2.3@.
packagePattern :: Regex
packagePattern = regex "`((?:(?:npm|crate) )?(?:@?[\\w.-]+/)?[\\w.-]+@\\d+\\.\\d+\\.\\d+[\\w.-]*)`"

-- | A bare issue number, which GitHub links to the Fund's own repository.
bareRefPattern :: Regex
bareRefPattern = regex "(?<![\\w/&#])#(\\d{1,5})\\b"

-- | A word that names a milestone or a phase, not an issue: a bare number
-- after one is none, though GitHub would link it to the Fund's issues.
notAnIssue :: Regex
notAnIssue =
  regexI
    "\\b(?:milestones?|phases?|steps?|items?|criteri(?:on|a)|deliverables?|parts?|tiers?|sections?|no\\.?|number)\\s*$"

-- | A party ID: a name, then the fingerprint of its key.
partyPattern :: Regex
partyPattern = regex "\\b([A-Za-z0-9_.:-]{1,185})::(1220[0-9a-f]{64})\\b"

-- | An update ID, which is not the fingerprint of a party ID.
updatePattern :: Regex
updatePattern = regex "(?<!::)\\b(1220[0-9a-f]{64})\\b"

-- | A commit a report pins a repository to: two backticked cells of a
-- table, @`owner/repo` | `sha`@, or a full SHA in the text. A full stop
-- may end the sentence after a SHA.
pinPattern :: Regex
pinPattern = regex "`([\\w.-]+/[\\w.-]+)`\\s*\\|\\s*`([0-9a-f]{7,40})`|(?<![\\w/.-])([0-9a-f]{40})(?![\\w/-]|\\.\\w)"

-- | A test run's output, pasted in the report: a runner's own words for a
-- count of what passed. A count in a sentence is the team's word about a
-- run, not a log.
testLogPattern :: Regex
testLogPattern =
  regexI
    ( "\\b\\d+ (?:passed|passing)\\b|\\bTests run: \\d+\\b"
        <> "|\\b\\d+ tests? pass\\w*\\b|\\b\\d+ tests?, \\d+ failed\\b"
    )

-- | Cargo's summary line of a run that passed: a log wherever it stands,
-- since no sentence is worded so.
cargoResultPattern :: Regex
cargoResultPattern = regexI "\\btest result: ok\\b"

-- | A Markdown link or image, whole, and a bare address: the text with
-- neither names no issue of its own through a link's label or a page's
-- address.
withoutLinks :: Text -> Text
withoutLinks = replaceAll bareUrlPattern " " . replaceAll markdownLink " "
  where
    markdownLink = regex "\\[[^\\]]*\\]\\([^)]*\\)"

-- | The text without the code spans and code blocks the parser finds in
-- it, where GitHub links no issue number.
withoutCode :: Text -> Text
withoutCode text = foldr (\(_, content) -> T.replace ("`" <> content <> "`") " ") prose (codeSpans text)
  where
    prose = T.unlines (map snd (linesOutsideCode text))

-- | The words right before the bare issue number at a place of the text, on
-- the number's own line and without marks of emphasis.
wordsBefore :: Text -> Int -> Text
wordsBefore text at = T.filter notEmphasis (T.dropWhileEnd isWordChar (T.takeWhileEnd (/= '\n') (T.take at text)))
  where
    isWordChar c = c /= ' ' && c /= '\t'
    notEmphasis c = c /= '*' && c /= '_'

-- | One of each, by kind and what it names: a link read twice names once. A
-- path that only labels a link to it is no artifact beside that link, since
-- the files check leaves it to the check of the link.
artifactsIn :: Text -> [Artifact]
artifactsIn text =
  nubOrd
    ( urlArtifacts
        <> pathArtifacts
        <> packageArtifacts
        <> pullArtifacts
        <> bareRefArtifacts
        <> partyArtifacts
        <> updateArtifacts
        <> pinArtifacts
        <> logArtifacts
    )
  where
    urlArtifacts =
      [Artifact KindUrl (normaliseUrl url) | url <- urls, isWeb url, not (matches fundPullPattern url)]
    urls = map linkUrl (links text) <> bareAddresses text
    pathArtifacts =
      [ Artifact KindPath p
      | (at, line) <- zip [1 ..] (T.lines text)
      , groups <- groupsOf pathPattern line
      , Just p <- [firstFull groups]
      , not (matches notAPath p)
      , not (matches libraryName p)
      , (at, p) `notElem` labels
      ]
    labels = pathLabels text
    packageArtifacts =
      [Artifact KindPackage p | groups <- groupsOf packagePattern text, Just p <- [firstFull groups]]
    pullArtifacts = map (Artifact KindPull) (shortPulls text)
    bareRefArtifacts =
      [ Artifact KindUrl ("https://github.com/" <> fundRepo <> "/issues/" <> number)
      | prose <- [withoutLinks (withoutCode text)]
      , (at, _, [number]) <- located bareRefPattern prose
      , not (matches notAnIssue (wordsBefore prose at))
      ]
    partyArtifacts =
      [ Artifact KindParty (name <> "::" <> ident)
      | [name, ident] <- groupsOf partyPattern text
      ]
    updateArtifacts =
      [Artifact KindUpdate ident | [ident] <- groupsOf updatePattern text]
    pinArtifacts =
      [ Artifact KindPin ref
      | groups <- groupsOf pinPattern text
      , Just ref <- [firstFull (drop 1 groups)]
      ]
    logArtifacts = [Artifact KindLog "test output" | showsTestLog text]

-- | Whether a text holds a test run's output: cargo's summary line anywhere,
-- or in code a runner's count or an output in which 'testCounts' counts a
-- test that ran its work and passed.
showsTestLog :: Text -> Bool
showsTestLog text = matches cargoResultPattern text || any isLog (codeTexts text)
  where
    isLog code = matches testLogPattern code || maybe False ((> 0) . countedTests) (testCounts code)

-- | The addresses in the text, those in code too, which 'links' leaves out,
-- each without the marks that end it.
bareAddresses :: Text -> [Text]
bareAddresses text = [address | line <- T.lines text, address <- bareAddressesOfLine line]
  where
    bareAddressesOfLine line = go line
      where
        go rest = case T.breakOn "http" rest of
          (before, after)
            | T.null after -> []
            | startsWord before -> go (T.drop 4 after)
            | otherwise ->
                let url = T.takeWhile (not . isEnd) after
                 in withoutEndMarks url : go (T.drop (T.length url) after)
        startsWord before = case T.unsnoc before of
          Just (_, c) -> isWordChar c
          Nothing -> False
        isEnd c = c `elem` (" \t)]<>\"'`|" :: String)
        isWordChar c = c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z'] || c `elem` ['0' .. '9'] || c `elem` ("_./-@" :: String)

-- | The first group of a match that captured anything, where at most one
-- of the alternatives did.
firstFull :: [Text] -> Maybe Text
firstFull = find (not . T.null)

-- | The groups of every match that captured anything, without the whole
-- match: 'R.allCaptures' gives an empty text for a group that captured
-- nothing.
groupsOf :: Regex -> Text -> [[Text]]
groupsOf pattern text = filter (any (not . T.null)) (R.allCaptures pattern text)

-- | What the checks found about one artifact: it opens, the thing is not
-- there, or it may exist, though no check opened it.
data ArtifactState
  = -- | The checks opened it, or found nothing against it.
    ArtifactOk
  | -- | A check shows the thing does not exist.
    ArtifactDead
  | -- | It may exist, but the bot cannot open it, or its failed check does
    -- not show that it is gone: a private repository, a sign-in, another
    -- Fund issue, an update another network holds, a path whose link names a
    -- tag or a commit, where the check does not look it up.
    ArtifactUnreachable
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The checks that open links.
evidenceChecks :: [Check] -> [Check]
evidenceChecks = filter ((== "MS-EVIDENCE") . checkRule)

-- | The lines a report claim cites, as the reviewer reads them: what the
-- grantee wrote, without hidden text or what they quote from someone else.
citedLines :: Context -> ClaimInput -> Text
citedLines context = \case
  ReportText commentId from to -> case commentWithId context commentId of
    Nothing -> ""
    Just comment -> linesWithFences from to (ownText (visible (reportBody comment)))
  _ -> ""

-- | Lines of a text, and the fences of each code block they reach into, so
-- that what is code in the text is code in them too. Lines that reach into
-- no code block come without their indent.
linesWithFences :: Int -> Int -> Text -> Text
linesWithFences from to text = T.intercalate "\n" (map unindented kept)
  where
    kept = [line | (n, line) <- zip [1 ..] (T.lines text), from <= n && n <= to || isFence line && any (endsAt n) blocks]
    isFence line = any (`T.isInfixOf` line) ["```", "~~~"]
    endsAt n (first, final) = n == first || n == final
    -- the code blocks the lines reach into
    blocks = filter (\(first, final) -> first <= to && from <= final) (outlineCodeBlocks (outline text))
    -- read alone with its indent, a nested item would be code
    unindented = if null blocks then T.stripStart else id

-- | Whether the report says the evidence went to the committee only, is
-- private or is offered on request: what such evidence covers is Can't
-- verify, never missing.
saysPrivate :: Text -> Bool
saysPrivate text = matches privatePattern text || offersOnRequest text

-- | Whether the report offers something to those who ask for it, as in "the
-- signed letter can be shared with the committee on request".
offersOnRequest :: Text -> Bool
offersOnRequest = matches offerPattern

-- | The words of such an offer, with at most eight words before "on request",
-- which may stand in bold, in brackets or after a comma. "On demand" offers
-- only what is available, by itself or to somebody, since a program builds,
-- loads and sends things on demand too.
offerPattern :: Regex
offerPattern =
  regexI
    ( "\\b(?:(?:available|be given|disclosed|granted|provided?|shared?|sen[dt]|supplied)"
        <> before
        <> "(?:up)?on\\s+request|available(?=[\\s*(,]+(?:for|on|to)\\b)"
        <> before
        <> "on\\s+demand)\\b"
    )
  where
    -- a relative clause says something else, as in "an API that answers on request"
    before = "(?:[\\s*]+(?!(?:that|which|whose)\\b)[\\w&'\8217-]+){0,8}[\\s*(,]+"

privatePattern :: Regex
privatePattern =
  regexI
    ( "\\b(confidential\\w*|privately|private (?:repo\\w*|data|channel)|by e-?mail|e-?mailed"
        <> "|directly with the (?:T&O|tech (?:&|and) ops|committee|foundation)"
        <> "|(?:to|with) the committee only|committee[- ]only|under (?:an )?NDA|via Slack|on Slack)\\b"
    )

-- | Whether the text says a criterion is not delivered now: deferred,
-- descoped, moved or dropped. "Instead of", "replaced" and "moved to" may
-- as well say how a delivered item was built, so they are no deferral.
saysDeferred :: Text -> Bool
saysDeferred = matches (regexI ("\\b(" <> T.intercalate "|" deferralWords <> ")\\b"))

deferralWords :: [Text]
deferralWords =
  [ "deferred"
  , "defer(?:ring)?"
  , "descoped"
  , "de-?prioriti[sz]ed"
  , "postponed"
  , "not (?:yet )?delivered"
  , "not part of this"
  , "out of scope"
  , "removed from (?:the )?scope"
  , "will (?:be )?(?:deliver|ship|complet)\\w* (?:in|with|as part of)"
  ]

-- | Whether the text says a criterion changed: any of the deferral words,
-- or the words of a change that delivered something else instead.
saysChanged :: Text -> Bool
saysChanged =
  matches . regexI $
    "\\b(" <> T.intercalate "|" (deferralWords <> ["instead of", "replaced", "moved to", "dropped", "amend\\w*", "scope (?:change|adjustment|flexibility)"]) <> ")\\b"

-- | Whether a failed check shows the thing it looked at does not exist, as
-- against a check that could not be completed or found it closed to the
-- bot. A 404 from an API path that only takes POST is no absence.
showsAbsence :: Check -> Bool
showsAbsence check
  | checkStatus check /= Fail || checkCode check /= Just Absent = False
  | checkRule check `elem` ["MS-FILES", "MS-REF"] = True
  | checkRule check == "MS-EVIDENCE" = not (isApi (checkSubject check))
  | otherwise = False

-- | Whether an address is one of an API. A page of GitHub or of a registry
-- is none, whatever its repository, tag or package is called.
isApi :: Text -> Bool
isApi url = classifyLink url == LinkWeb && matches apiPattern url

-- | An address of an API: a host whose name starts with @api.@, or a path
-- with @/api@ or a version in it, its base path too.
apiPattern :: Regex
apiPattern = regexI "^https?://api\\.|/(?:api|v\\d+)(?:[/?#]|$)"

-- | Whether a check found that the thing may exist, but cannot be opened from
-- outside: a private repository or a sign-in. An update that the network
-- rejected counts too, since it shows no delivered work either.
cannotOpen :: Check -> Bool
cannotOpen check
  | checkRule check == "MS-EVIDENCE" =
      checkCode check `elem` [Just MaybePrivate, Just SignIn]
  | checkRule check == "MS-ONCHAIN" = checkStatus check == Fail
  | otherwise = False

-- | Whether a check is the link check of an amendment to the proposal: it
-- opens no other pull request of the Fund
-- ('Dfreview.Checks.Links.amendsProposal'), while an attestation may link any.
-- It shows nothing of the delivery.
checksAmendment :: Check -> Bool
checksAmendment check = case classifyLink (checkSubject check) of
  LinkPull repo _ -> checkRule check == "MS-EVIDENCE" && sameRepo repo fundRepo
  _ -> False

-- | What the code checks found about one artifact. A link to another
-- issue of the Fund names another milestone, which the review does not
-- open, so it can neither show nor disprove anything here.
stateOf :: Context -> [Check] -> Artifact -> (ArtifactState, Maybe Text)
stateOf context checks artifact = case artifactKind artifact of
  KindUrl
    | otherIssue -> (ArtifactUnreachable, Just "it is another issue of the Fund, which this review does not open")
    | otherwise -> firstFound (map ofCheck (evidenceChecks checks))
  KindPath -> firstFound (map ofCheck (filter ((== "MS-FILES") . checkRule) checks))
  KindPackage -> firstFound (map ofCheck (filter ((== "MS-VERSION") . checkRule) checks))
  KindUpdate -> firstFound (map ofCheck (filter ((== "MS-ONCHAIN") . checkRule) checks))
  _ -> (ArtifactOk, Nothing)
  where
    ref = artifactRef artifact
    otherIssue = case captures fundIssueOf ref of
      Just [number] -> readMaybe (T.unpack number) /= Just (issueRefNumber (contextIssue context))
      _ -> False
    fundIssueOf = regexI "^https://github\\.com/canton-foundation/canton-dev-fund/issues/(\\d+)$"
    ofCheck check
      | sameUrl && cannotOpen check = Just (ArtifactUnreachable, detail)
      | sameUrl && showsAbsence check = Just (if mayOpen then ArtifactUnreachable else ArtifactDead, detail)
      | artifactKind artifact == KindPath
          && showsAbsence check
          && namesPath detail =
          Just (ArtifactDead, detail)
      -- the check names an update ID by its first 12 characters
      | artifactKind artifact == KindUpdate
          && T.isInfixOf (T.take 12 ref) detail =
          Just (ArtifactUnreachable, detail)
      | otherwise = Nothing
      where
        sameUrl = normaliseUrl (checkSubject check) == ref
        detail = checkDetail check
    -- whether the link may open though its check found nothing there: a
    -- path in a delivered repository is looked up at the delivered commit
    -- and on the link's branch, but not at a tag or a commit the link
    -- names; GitHub answers 404 for a raw file of a repository it does not
    -- show; and a host with no page at its root answers 404 there while it
    -- is up
    mayOpen = case classifyLink ref of
      LinkBlob repo _ _ -> delivered repo
      LinkTree repo _ _ -> delivered repo
      LinkWeb -> matches rawOrRootPattern ref
      _ -> False
    delivered repo = any (sameRepo repo) (contextRepos context)
    -- the path as the files check writes it, whole in the list of its
    -- sentence, so that a.md is not read in docs/a.md, nor report/ in the
    -- sentence's own words
    namesPath detail = any (listedIn detail) (candidatePaths [ref])
    listedIn sentence path = matches (regex ("(?:names |, | and )" <> literal path <> "(?=, | and )")) sentence

-- | A raw file of a GitHub repository, or a host's root, which an address
-- may name with a fragment.
rawOrRootPattern :: Regex
rawOrRootPattern = regexI "^https?://(?:raw\\.githubusercontent\\.com/|[^/?#]+/?(?:#|$))"

-- | The first finding, in the checks' order.
firstFound :: [Maybe (ArtifactState, Text)] -> (ArtifactState, Maybe Text)
firstFound findings = case catMaybes findings of
  (state, why) : _ -> (state, Just why)
  [] -> (ArtifactOk, Nothing)

-- | The accepted claims a mapping cites.
citedClaims :: Map Text VerifiedClaim -> Mapping -> [VerifiedClaim]
citedClaims accepted mapping = mapMaybe (`Map.lookup` accepted) (mappingClaims mapping)

-- | The dead links and paths, in words, when the code checks show that
-- all the evidence the claims cite is gone. Empty when a claim is a quote
-- on a page or a code check, or when anything in the cited lines opens,
-- could not be opened or was not checked.
deadEvidence :: Context -> [Check] -> [VerifiedClaim] -> [Text]
deadEvidence context checks cited
  | all isReportText cited && all gone held = map deadWords held
  | otherwise = []
  where
    held = nubOrd (concatMap (artifactsIn . citedLines context . claimInput) cited)
    gone artifact = fst (stateOf context checks artifact) == ArtifactDead
    deadWords artifact =
      artifactRef artifact <> case artifactKind artifact of
        KindPath -> " is not in the delivered commit"
        _ -> " does not open"

-- | The claims the map may cite: report lines, a quote on a page it read,
-- and a code check. Every other kind names a place no one re-reads.
mapClaimKinds :: [Text]
mapClaimKinds = ["REPORT_TEXT", "URL_TEXT", "DELIVERED_PAGE", "CODE_CHECK"]

-- | The rules whose pass is a fact about the delivered work, which a code
-- check claim may cite as evidence. A check of the report itself names the
-- report, not the delivery.
observingRules :: [Text]
observingRules = ["MS-EVIDENCE", "MS-FILES", "MS-VERSION", "MS-REF", "MS-NAMES", "MS-LICENSE", "MS-ONCHAIN"]

-- | Why the completeness pass may not drop the ask of an item with these
-- claims. The reason can lie in the milestone's own words, so its lines count
-- here. The lines of a file count only for the item on the docs, whose ask
-- quotes those of a README.
judgeDrop :: ChecklistItem -> Map Text VerifiedClaim -> [Text] -> Either Text ()
judgeDrop _ _ [] = Left "cite at least one accepted claim that shows why the report need not add it"
judgeDrop item accepted claims = citable (["TEXT_AT_REF" | SignalDocsMatch `elem` itemPresentIf item] <> ["SPEC_TEXT"] <> mapClaimKinds) accepted claims

-- | Whether the claims are ones that code accepted, each of a kind that may
-- be cited here, or why not.
citable :: [Text] -> Map Text VerifiedClaim -> [Text] -> Either Text ()
citable kinds accepted claims
  | Just ident <- find (`Map.notMember` accepted) claims = Left ("not accepted claims: " <> ident)
  | Just wrong <- find (`notElem` kinds) cited = Left (wrong <> " claims are not used here; cite claims of " <> sentenceList kinds)
  | otherwise = Right ()
  where
    cited = map (claimType . claimInput) (mapMaybe (`Map.lookup` accepted) claims)

-- | The code's reading of what the completeness pass set for one criterion,
-- or why it is refused. The model names a status and the claims; code
-- checks that every claim is one it accepted, of a kind this pass uses,
-- and that they say what the status says they say.
judgeMapping :: Context -> [Check] -> Map Text VerifiedClaim -> Mapping -> Either Text ()
judgeMapping context checks accepted mapping
  | Left why <- citable mapClaimKinds accepted claims = Left why
  | otherwise = case mappingStatus mapping of
      MapNone
        | not (null claims) -> Left noneRefusal
      MapStatement -> statement
      MapNotDelivered
        | not (any (saysChanged . citedWords) cited) -> Left notDeliveredRefusal
      MapPrivate
        | not (any saysPrivateOrWalled cited) -> Left privateRefusal
      MapEvidence
        | null cited -> Left "evidence needs at least one accepted claim"
        | not (any holdsSomething cited) -> Left noArtifactRefusal
      _ -> Right ()
  where
    claims = mappingClaims mapping
    cited = citedClaims accepted mapping
    citedWords claim = citedLines context (claimInput claim)
    statement
      | null cited = Left statementEmptyRefusal
      | not (all isReportText cited) = Left statementReportOnlyRefusal
      | not (null held) = Left (heldRefusal held)
      | saysPrivate (T.unlines (map citedWords cited)) = Left statementPrivateRefusal
      | saysDeferred (T.unlines (map citedWords cited)) = Left statementDeferredRefusal
      | otherwise = Right ()
    held =
      nubOrd
        [ artifactKindWord (artifactKind artifact)
        | (comment, (from, to)) <- Map.toList (Map.fromListWith widest citedRanges)
        , artifact <- artifactsIn (citedLines context (ReportText comment from to))
        ]
    -- a line with a link between two cited lines belongs to the statement too
    citedRanges = [(comment, (from, to)) | ReportText comment from to <- map claimInput cited]
    widest (from, to) (from', to') = (min from from', max to to')
    saysPrivateOrWalled claim = case claimInput claim of
      ReportText{} -> saysPrivate (citedWords claim)
      CodeCheck ident -> onCheck walled ident
      _ -> False
    holdsSomething claim = case claimInput claim of
      ReportText{} -> not (null (artifactsIn (citedWords claim)))
      UrlText{} -> True
      DeliveredPage{} -> True
      CodeCheck ident -> onCheck observed ident
      _ -> False
    onCheck holds = maybe False holds . checkWithId checks
    walled check = checkRule check == "MS-EVIDENCE" && cannotOpen check
    observed check =
      checkRule check `elem` observingRules
        && not (showsAbsence check)
        && not (cannotOpen check)
        && not (checksAmendment check)

-- | The refusals, in the words the model is told.
noneRefusal, statementEmptyRefusal, statementReportOnlyRefusal, statementPrivateRefusal, statementDeferredRefusal :: Text
noneRefusal =
  "none cites no claims: set evidence, statement, not_delivered or private"
    <> " if a claim shows what the report gives for the item"
statementEmptyRefusal =
  "a statement cites the REPORT_TEXT claims of the report lines that speak of the item;"
    <> " where the report gives nothing for it, set none"
statementReportOnlyRefusal =
  "a statement cites report lines only, and another kind of claim is something a reviewer"
    <> " can open: set evidence if it shows what the item asks, else cite only the lines of the statement"
statementPrivateRefusal =
  "the cited lines say that evidence went to the committee only, is private or is offered on request, which"
    <> " private records: set private if they say so of all that the item asks for; if they say it of a part of it"
    <> " or of another thing, cite the statement's lines without those words, or set none where they share a line"
    <> " with the statement"
statementDeferredRefusal =
  "the cited lines say that something is deferred or not delivered, which not_delivered records:"
    <> " set not_delivered if they say so of this item; if they say it of another thing, cite the"
    <> " statement's lines without those words, or set none where they share a line with the statement"

-- | What the cited lines and those between them hold, in the refusal that
-- says a statement holds nothing to open.
heldRefusal :: [Text] -> Text
heldRefusal kinds =
  "the cited lines, or a line between them, hold something a reviewer can open: "
    <> T.intercalate ", " kinds
    <> ". A statement holds nothing to open: set evidence if it shows what the item asks;"
    <> " if it shows another thing, cite lines of the statement with none of it in or between them,"
    <> " or set none where it shares a line with the statement"

notDeliveredRefusal, privateRefusal, noArtifactRefusal :: Text
notDeliveredRefusal =
  "cite the report line that says the item was deferred, changed or not delivered;"
    <> " the cited lines do not say so"
privateRefusal =
  "cite the report line that says the evidence went to the committee only, is private or is offered on request,"
    <> " or the code check that found the links private"
noArtifactRefusal =
  "the cited report lines hold nothing a reviewer can open: no link, file path, package version,"
    <> " pull request, update ID or test log, which is a run's output pasted in code. Cite lines that"
    <> " do where what they hold shows what the item asks; where the report gives only these lines for"
    <> " the item, set statement; or set none"
