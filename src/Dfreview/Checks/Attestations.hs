-- | AT-ATTEST and AT-TRACE. An attestation the report links is read from
-- GitHub to see whether the account the report names posted it. A posted
-- test log, and a GitHub Actions run the report links, are held to the
-- delivered commits and to the tests the delivered code defines.
module Dfreview.Checks.Attestations
  ( Attestation (..)
  , findAttestations
  , attestationChecks
  , LinkedRun (..)
  , linkedRuns
  , CiRun (..)
  , runVerdict
  , runVerdicts
  , commitVerdict
  , isDelivered
  , missingCheck
  ) where

import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))

import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (partitionEithers)
import Data.List (find, nub)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..), deliveredTrees, unreadRepos)
import Dfreview.Checks.Names (holdsWord)
import Dfreview.Checks.Repos (sameRepo)
import Dfreview.Checks.Trace (ciRunOf, ciRunPath, definedBy, logCommits, logTests, looksLikeTestLog, testSource)
import Dfreview.Checks.Url (LinkKind (..), classifyLink)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.GitHub (Comment (..), GhError (..), GitHub, Issue (..), Pull (..), describeError, getComment, getComments, getIssue, getPull, ghGet)
import Dfreview.Markdown (Link (..), codeBlocks, lineOfLink, links, ownText)
import Dfreview.Regex (Regex, capture, filledGroups, matches, regex, regexI)
import Dfreview.Text (isAre, mentioned, plural, sentenceList)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..), reportNames)
import Dfreview.Types.Milestone (Context (..), NamedCommit (..), ReportComment (..), Target (..))
import Dfreview.Types.Run (runUrl)
import Dfreview.Workspace (workspaceRead)

-- | A link the report presents as an attestation, with the account it names.
data Attestation = Attestation
  { attestationUrl :: Text
  -- ^ The address of the linked comment or item.
  , attestationLogin :: Text
  -- ^ The account the report says gave it, without the at sign.
  , attestationLine :: Int
  -- ^ Its line in the delivery comment.
  }
  deriving stock (Eq, Show)

-- | The links of a report that read as an attestation. Such a link points
-- to a GitHub issue, pull request or comment; its label or its line speaks
-- of an attestation, testimonial, endorsement, confirmation, feedback or a
-- letter of support; and the same text names the account that gave it.
findAttestations :: Text -> [Link] -> [Attestation]
findAttestations text = nub . concatMap attestationOf . filter linkedItem
  where
    linkedItem link = isItemLink (classifyLink (linkUrl link))
    attestationOf link =
      case namedLogin (contextOf link) of
        Just login
          | matches attestationWords (contextOf link) ->
              [Attestation{attestationUrl = linkUrl link, attestationLogin = login, attestationLine = linkLine link}]
        _ -> []
    contextOf link = linkLabel link <> " " <> lineOfLink text link

isItemLink :: LinkKind -> Bool
isItemLink kind = case kind of
  LinkIssue _ _ -> True
  LinkPull _ _ -> True
  LinkIssueComment _ _ -> True
  _ -> False

attestationWords :: Regex
attestationWords =
  regexI
    "\\b(attest\\w*|testimon\\w*|endors\\w*|confirm\\w*|feedback from|letters? of support|LOIs?)\\b"

namedLogin :: Text -> Maybe Text
namedLogin = capture loginRe

loginRe :: Regex
loginRe = regex "(?<![\\w./@])@([A-Za-z0-9](?:[A-Za-z0-9-]*[A-Za-z0-9])?)"

-- | The attestation and test-log checks of the delivery.
attestationChecks :: CheckInput -> IO [Check]
attestationChecks input = do
  attestations <- mapM (attestationCheck input) (attestationsOf input)
  trace <- traceChecks input
  pure (attestations <> trace)

attestationsOf :: CheckInput -> [Attestation]
attestationsOf input =
  concat
    [ findAttestations (ownText (reportBody comment)) (links (ownText (reportBody comment)))
    | comment <- contextDelivery (inputContext input)
    ]

attestationCheck :: CheckInput -> Attestation -> IO Check
attestationCheck input attestation = do
  answer <- postedBy (inputGitHub input) attestation
  pure $ case answer of
    Left GhNotFound -> (unread "GitHub does not have it"){checkCode = Just Absent}
    Left err -> unread (describeError err)
    Right posted -> uncurry verdict (attestationVerdict (inputGrantees input) attestation posted)
  where
    verdict = finding input "AT-ATTEST" attestation
    unread why = verdict Unverified ("the linked comment or thread could not be read: " <> why)

-- | Whether the account the report names posted what an attestation links,
-- given the grantee's logins. One comment by another account fails. A thread
-- without that account is unverified, since not all of a thread is read,
-- such as the reviews of a pull request. An account of the grantee's own is
-- no third party.
attestationVerdict :: [Text] -> Attestation -> Posted -> (Status, Text)
attestationVerdict grantees attestation = \case
  OneComment author
    | isNamed attestation author -> byNamed ("The comment is by @" <> author)
    | otherwise -> (Fail, reportNames (named <> ", but the comment is by @" <> author <> "."))
  WholeThread opener commenters
    | isNamed attestation opener -> byNamed ("The linked thread was opened by @" <> opener)
    | Just commenter <- find (isNamed attestation) commenters ->
        byNamed ("A comment in the linked thread is by @" <> commenter)
    | otherwise ->
        (Unverified, reportNames (named <> ", but the linked thread was opened by @" <> opener <> ", and no comment by " <> named <> " was found in it."))
  where
    named = "@" <> attestationLogin attestation
    byNamed posted
      | any (isNamed attestation) grantees =
          (Unverified, sentence <> ", but that account is one of the grantee's own.")
      | otherwise = (Pass, sentence <> ".")
      where
        sentence = posted <> ", the account the delivery report names"

-- | Whether a login is the account the report names, in any letter case.
isNamed :: Attestation -> Text -> Bool
isNamed attestation login = T.toLower login == T.toLower (attestationLogin attestation)

finding :: CheckInput -> Text -> Attestation -> Status -> Text -> Check
finding input rule attestation status detail =
  (check (inputRules input) rule status (attestationUrl attestation) detail)
    { checkUrl = Just (attestationUrl attestation)
    , checkLine = Just (attestationLine attestation)
    }

-- | Who posted what an attestation links.
data Posted
  = -- | The author of the one comment it links.
    OneComment Text
  | -- | Who opened the issue or the pull request it links, and who commented
    -- there.
    WholeThread Text [Text]

-- | Read from GitHub who posted what an attestation links. The comments of a
-- thread are read only when another account than the report names opened it.
postedBy :: GitHub -> Attestation -> IO (Either GhError Posted)
postedBy gh attestation = case classifyLink url of
  LinkIssue repo number -> getIssue gh repo number >>= thread repo number . fmap issueAuthor
  LinkPull repo number -> case filledGroups reviewComment url of
    [ident] -> oneComment (ghGet gh ("repos/" <> repo <> "/pulls/comments/" <> ident))
    _ -> getPull gh repo number >>= thread repo number . fmap pullAuthor
  LinkIssueComment repo ident -> oneComment (getComment gh repo ident)
  _ -> pure (Left (GhFailed "the link is not a comment this check reads"))
  where
    url = attestationUrl attestation
    oneComment answer = fmap (OneComment . commentAuthor) <$> answer
    thread repo number = \case
      Right opener
        | not (isNamed attestation opener) ->
            fmap (WholeThread opener . map commentAuthor) <$> getComments gh repo number
      answer -> pure ((`WholeThread` []) <$> answer)

-- | The id of a comment on a line of a pull request, at the end of its link
-- from the conversation or from the changed files.
reviewComment :: Regex
reviewComment = regex "#(?:discussion_)?r([0-9]+)$"

-- | The test runs of the delivery report, held to the delivered commits
-- and to the delivered test code: each fenced block that reads as test
-- output, and each GitHub Actions run the report links. A run's commit is
-- the one GitHub records for it, so a posted log that names no commit is
-- held to the commits of the runs its comment links.
traceChecks :: CheckInput -> IO [Check]
traceChecks input = do
  (linked, logs) <- unzip <$> traverse commentTrace comments
  tests <- testChecks input (concatMap snd comments)
  pure (runVerdicts rules targets unresolved (concat linked) <> concat logs <> tests)
  where
    rules = inputRules input
    targets = contextTargets (inputContext input)
    unresolved = inputUnresolved input
    -- the text of each comment, with the test logs in it
    comments = [(text, logBlocks text) | comment <- contextDelivery (inputContext input), let text = ownText (reportBody comment)]
    -- the runs that a comment links, each with GitHub's answer, and the
    -- verdicts on its test logs
    commentTrace (text, blocks) = do
      let linked = take 10 (linkedRuns text)
      answers <- mapM (readRun input) linked
      let runCommits = nubOrd [ciHeadSha run | Right run <- answers]
          logs = [commitVerdict rules line targets unresolved (logCommits block) runCommits | (line, block) <- blocks]
      pure (zip linked answers, logs)

-- | An Actions run that a comment links.
data LinkedRun = LinkedRun
  { linkedRepo :: Text
  , linkedId :: Int
  , linkedLine :: Int
  -- ^ The first line of the comment that links it.
  }
  deriving stock (Eq, Show)

-- | The Actions runs a comment links, each once, whatever the letter case of
-- its repository's name.
linkedRuns :: Text -> [LinkedRun]
linkedRuns text =
  nubOrdOn
    (\run -> (T.toLower (linkedRepo run), linkedId run))
    [ LinkedRun{linkedRepo = repo, linkedId = ident, linkedLine = linkLine link}
    | link <- links text
    , Just (repo, ident) <- [ciRunOf (linkUrl link)]
    ]

-- | The code blocks of a comment that read as test output, each with its
-- first line.
logBlocks :: Text -> [(Int, Text)]
logBlocks = filter (looksLikeTestLog . snd) . codeBlocks

-- | What GitHub records of an Actions run: the commit it ran at, and how
-- it ended (@success@, @failure@ and so on; nothing while it runs).
data CiRun = CiRun
  { ciHeadSha :: Text
  , ciConclusion :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON CiRun where
  parseJSON = withObject "workflow run" $ \o -> do
    sha <- o .: "head_sha"
    conclusion <- o .:? "conclusion"
    pure CiRun{ciHeadSha = sha, ciConclusion = conclusion}

readRun :: CheckInput -> LinkedRun -> IO (Either GhError CiRun)
readRun input run = ghGet (inputGitHub input) (ciRunPath (linkedRepo run) (linkedId run))

-- | Whether a commit, full or short, is one of the delivered commits.
isDelivered :: [Target] -> Text -> Bool
isDelivered targets sha = any (\target -> isShortOf (targetSha target) sha) targets

-- | What to say of the first of these commits that the report names beside a
-- delivered one, by the report's words for it, such as an earlier release.
alsoNamed :: [Target] -> [Text] -> Maybe Text
alsoNamed targets commits =
  listToMaybe
    [ namedHow named <> ", which the delivery report names beside the delivered version"
    | sha <- commits
    , named <- concatMap targetAlsoNamed targets
    , isShortOf (namedSha named) sha
    ]

-- | Whether a commit, full or short, is the one with this full hash.
isShortOf :: Text -> Text -> Bool
isShortOf full sha = T.toLower sha `T.isPrefixOf` T.toLower full

-- | The verdicts on the Actions runs that the report links, each run with
-- GitHub's answer. A report may link the run of a merged pull request, or in
-- an earlier comment that of an earlier commit, beside the run of the
-- delivered commit. So when a run of a repository passed, another run of it
-- does not fail only because it ran at another commit.
runVerdicts :: Rules -> [Target] -> [Text] -> [(LinkedRun, Either GhError CiRun)] -> [Check]
runVerdicts rules targets unresolved answered = map besideOthers judged
  where
    judged = [(run, uncurry (runVerdict rules targets unresolved) run) | run <- answered]
    passed = [linkedRepo linked | ((linked, _), verdict) <- judged, checkStatus verdict == Pass]
    besideOthers ((linked, answer), verdict)
      | checkStatus verdict == Fail
      , Right run <- answer
      , not (isDelivered targets (ciHeadSha run))
      , any (sameRepo (linkedRepo linked)) passed =
          verdict{checkStatus = Unverified, checkDetail = checkDetail verdict <> " Another linked run of the repository succeeded at one."}
      | otherwise = verdict

-- | Whether a linked Actions run ran at a delivered commit and succeeded. A
-- run of a repository whose delivered commit is not known may have run at
-- that commit, so it does not fail, nor does an unfinished run at a known
-- one. A run at another version the report names shows that version and not
-- the delivered one, so it neither passes nor fails.
runVerdict :: Rules -> [Target] -> [Text] -> LinkedRun -> Either GhError CiRun -> Check
runVerdict rules targets unresolved linked answer =
  (check rules "AT-TRACE" status url detail){checkLine = Just (linkedLine linked), checkUrl = Just url}
  where
    repo = linkedRepo linked
    url = runUrl repo (linkedId linked)
    (status, detail) = case answer of
      Left GhNotFound -> (Unverified, "The linked CI run could not be read: GitHub does not have it.")
      Left err -> (Unverified, "The linked CI run could not be read: " <> describeError err)
      Right run
        | null targets ->
            (Unverified, atCommit <> ", and no delivered commit is known.")
        | isDelivered targets (ciHeadSha run) ->
            (delivered, atCommit <> ", a delivered commit, " <> ending)
        | any (sameRepo repo) unresolved ->
            (Unverified, atCommit <> ", and the delivered commit of " <> repo <> " is not known.")
        | Just version <- alsoNamed targets [ciHeadSha run] ->
            (Unverified, ranAt version <> ", " <> ending)
        | otherwise ->
            (Fail, atCommit <> ", which is not a delivered commit.")
        where
          atCommit = ranAt ("commit " <> T.take 12 (ciHeadSha run))
          -- the verdict on a run at a delivered commit, and how any run ended
          (delivered, ending) = case ciConclusion run of
            Just "success" -> (Pass, "and succeeded.")
            Just how -> (Fail, "but it ended as \"" <> how <> "\".")
            Nothing -> (Unverified, "but it has not finished.")
    ranAt place = "GitHub records that the linked CI run ran at " <> place

-- | Whether a test log belongs to a delivered commit: one of the commits
-- it names or, when it names none, one of the commits GitHub records for
-- the CI runs linked beside it. A log at another version the report names
-- neither passes nor fails, as a run at one does not. While a repository is
-- unresolved, another commit may be its delivered one.
commitVerdict :: Rules -> Int -> [Target] -> [Text] -> [Text] -> [Text] -> Check
commitVerdict rules line targets unresolved named runCommits =
  (check rules "AT-TRACE" status "Test log" detail){checkLine = Just line}
  where
    (commits, subject)
      | null named = (runCommits, "The posted test log names no commit. The CI run linked beside it ran at ")
      | otherwise = (named, "The test log names ")
    (status, detail) = case filter (isDelivered targets) commits of
      _ | null commits -> (Unverified, "The posted test log names no commit.")
      _ | null targets -> (Unverified, subject <> sentenceList (map (T.take 12) commits) <> ", and no delivered commit is known.")
      commit : _ -> (Pass, subject <> "commit " <> T.take 12 commit <> ", which is a delivered commit.")
      [] | Just version <- alsoNamed targets commits -> (Unverified, subject <> version <> ".")
      [] | not (null unresolved) -> (Unverified, subject <> sentenceList (map (T.take 12) commits) <> ", and the delivered commit of " <> sentenceList unresolved <> " is not known.")
      [] ->
        ( Fail
        , subject
            <> sentenceList (map (T.take 12) commits)
            <> ", which "
            <> isAre (length commits)
            <> " not a delivered commit."
        )

-- | The tests that these posted logs ('logBlocks') list, held to the
-- delivered files that can define one ('testSource'). Each file is read once
-- for all logs, and none when no log lists a test. With no delivered commit
-- there is no code to hold a test to, so nothing is said.
testChecks :: CheckInput -> [(Int, Text)] -> IO [Check]
testChecks input blocks
  | null (contextTargets (inputContext input)) = pure []
  | otherwise = do
      (partlyRead, sources) <-
        partitionEithers
          <$> sequence
            [ maybe (Left repo) Right <$> workspaceRead (inputWorkspace input) repo path
            | not (all (null . snd) logs)
            , (target, Just files) <- trees
            , let repo = targetRepo target
            , path <- files
            , testSource path
            ]
      -- a file that could not be read may define a test too
      let unread = nubOrd (unreadRepos trees (inputUnresolved input) <> partlyRead)
      pure (concatMap (ofLog unread sources) logs)
  where
    rules = inputRules input
    trees = deliveredTrees input
    logs = [(line, logTests block) | (line, block) <- blocks]
    ofLog unread sources (line, names) =
      missingCheck rules line unread (undefinedTests sources (take testsLookedUp names))
        <> unreadTests rules line names

-- | The most tests of one posted log that are looked up in the delivered
-- code.
testsLookedUp :: Int
testsLookedUp = 50

-- | The tests that none of these files defines ('definedBy').
undefinedTests :: [Text] -> [Text] -> [Text]
undefinedTests sources = filter (not . any held . definedBy)
  where
    held word = any (holdsWord word) sources

-- | The check of a log's tests that were not looked up, given the names it
-- lists: those after the first 'testsLookedUp', or all tests when no name
-- could be read.
unreadTests :: Rules -> Int -> [Text] -> [Check]
unreadTests rules line names
  | null names = [unread "No test name could be read in the posted test log."]
  | count > testsLookedUp = [unread ("The test log lists " <> plural count "test" <> onlyFirst)]
  | otherwise = []
  where
    count = length names
    onlyFirst = ", and only the first " <> T.pack (show testsLookedUp) <> " were looked up in the delivered code."
    unread detail = (check rules "AT-TRACE" Unverified "Tests not looked up" detail){checkLine = Just line}

-- | The tests a log lists that the delivered code does not define. While a
-- delivered tree, or a file of one, was not read, such a test may be
-- defined there, so the check is unverified.
missingCheck :: Rules -> Int -> [Text] -> [Text] -> [Check]
missingCheck _ _ _ [] = []
missingCheck rules line unread missing =
  [ ( check
        rules
        "AT-TRACE"
        status
        "Test names"
        ( "The test log names tests that the delivered code "
            <> notDefined
            <> mentioned missing
            <> ending
        )
    )
      { checkLine = Just line
      }
  ]
  where
    (status, notDefined, ending)
      | null unread = (Fail, "does not define: ", ".")
      | otherwise =
          (Unverified, "that was read does not define: ", "; the review did not read all the delivered code of " <> sentenceList unread <> ".")
