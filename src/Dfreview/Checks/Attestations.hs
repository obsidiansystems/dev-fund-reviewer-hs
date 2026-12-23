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
  , commitVerdict
  , isDelivered
  , missingCheck
  ) where

import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))

import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..), deliveredTrees, unreadRepos)
import Dfreview.Checks.Repos (sameRepo)
import Dfreview.Checks.Trace (ciRunOf, ciRunPath, logCommits, logTests, looksLikeTestLog, testIdent)
import Dfreview.Checks.Url (LinkKind (..), classifyLink)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.GitHub (Comment (..), GhError (..), Issue (..), Pull (..), describeError, getIssue, getPull, ghGet)
import Dfreview.Markdown (Link (..), codeBlocks, lineOfLink, links, ownText)
import Dfreview.Regex (Regex, allCaptures, matches, regex, regexI)
import Dfreview.Text (isAre, sentenceList)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Milestone (Context (..), ReportComment (..), Target (..))
import Dfreview.Types.Run (runUrl)
import Dfreview.Workspace (workspaceSearch)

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
namedLogin context =
  case allCaptures loginRe context of
    ((login : _) : _) -> Just login
    _ -> Nothing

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
  author <- authorOf input (classifyLink (attestationUrl attestation))
  pure $ case author of
    Left GhNotFound ->
      (finding input "AT-ATTEST" attestation Unverified "the comment could not be read: GitHub does not have it")
        { checkCode = Just Absent
        }
    Left err -> finding input "AT-ATTEST" attestation Unverified ("the comment could not be read: " <> describeError err)
    Right actual
      | T.toLower actual == T.toLower (attestationLogin attestation) ->
          finding
            input
            "AT-ATTEST"
            attestation
            Pass
            ("The comment is by @" <> actual <> ", the account the delivery report names.")
      | otherwise ->
          finding
            input
            "AT-ATTEST"
            attestation
            Fail
            ( "The delivery report names @"
                <> attestationLogin attestation
                <> ", but the comment is by @"
                <> actual
                <> "."
            )

finding :: CheckInput -> Text -> Attestation -> Status -> Text -> Check
finding input rule attestation status detail =
  (check (inputRules input) rule status (attestationUrl attestation) detail)
    { checkUrl = Just (attestationUrl attestation)
    , checkLine = Just (attestationLine attestation)
    }

authorOf :: CheckInput -> LinkKind -> IO (Either GhError Text)
authorOf input kind = case kind of
  LinkIssue repo number -> fmap issueAuthor <$> getIssue (inputGitHub input) repo number
  LinkPull repo number -> fmap pullAuthor <$> getPull (inputGitHub input) repo number
  LinkIssueComment repo ident -> do
    answer <-
      ghGet (inputGitHub input) ("repos/" <> repo <> "/issues/comments/" <> T.pack (show ident))
        :: IO (Either GhError Comment)
    pure (commentAuthor <$> answer)
  _ -> pure (Left (GhFailed "the link is not a comment this check reads"))

-- | The test runs of the delivery report, held to the delivered commits
-- and to the delivered test code: each fenced block that reads as test
-- output, and each GitHub Actions run the report links. A run's commit is
-- the one GitHub records for it, so a posted log that names no commit is
-- held to the commits of the runs its comment links.
traceChecks :: CheckInput -> IO [Check]
traceChecks input = concat <$> mapM commentTrace (contextDelivery (inputContext input))
  where
    rules = inputRules input
    targets = contextTargets (inputContext input)
    commentTrace comment = do
      let text = ownText (reportBody comment)
          linked = take 10 (linkedRuns text)
      answers <- mapM (readRun input) linked
      let runCommits = nubOrd [T.toLower (ciHeadSha run) | Right run <- answers]
      logs <-
        mapM
          (traceCheck input runCommits)
          [block | block <- codeBlocks text, looksLikeTestLog (snd block)]
      pure (zipWith (runVerdict rules targets (inputUnresolved input)) linked answers <> concat logs)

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
isDelivered targets sha = any (\target -> T.toLower sha `T.isPrefixOf` T.toLower (targetSha target)) targets

-- | Whether a linked Actions run ran at a delivered commit and succeeded. A
-- run of a repository whose delivered commit is not known may have run at
-- that commit, so it does not fail.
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
            (Unverified, "GitHub records that the linked CI run ran at commit " <> short run <> ", and no delivered commit is known.")
        | not (isDelivered targets (ciHeadSha run))
        , any (sameRepo repo) unresolved ->
            (Unverified, "GitHub records that the linked CI run ran at commit " <> short run <> ", and the delivered commit of " <> repo <> " is not known.")
        | not (isDelivered targets (ciHeadSha run)) ->
            (Fail, "GitHub records that the linked CI run ran at commit " <> short run <> ", which is not a delivered commit.")
        | ciConclusion run == Just "success" ->
            (Pass, "GitHub records that the linked CI run ran at commit " <> short run <> ", a delivered commit, and succeeded.")
        | otherwise ->
            ( Fail
            , "GitHub records that the linked CI run ran at commit "
                <> short run
                <> ", a delivered commit, but "
                <> maybe "it has not finished." (\c -> "it ended as \"" <> c <> "\".") (ciConclusion run)
            )
    short = T.take 12 . ciHeadSha

traceCheck :: CheckInput -> [Text] -> (Int, Text) -> IO [Check]
traceCheck input runCommits (blockLine, blockText) = do
  let targets = contextTargets (inputContext input)
      commitCheck = commitVerdict (inputRules input) blockLine targets (inputUnresolved input) (logCommits blockText) runCommits
      testNames = take 50 (logTests blockText)
      unread = unreadRepos (deliveredTrees input) (inputUnresolved input)
  missing <- missingTests input targets testNames
  pure (commitCheck : missingCheck (inputRules input) blockLine unread missing)

-- | Whether a test log belongs to a delivered commit: one of the commits
-- it names or, when it names none, one of the commits GitHub records for
-- the CI runs linked beside it. While a repository is unresolved, another
-- commit may be its delivered one.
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
      [] | not (null unresolved) -> (Unverified, subject <> sentenceList (map (T.take 12) commits) <> ", and the delivered commit of " <> sentenceList unresolved <> " is not known.")
      [] ->
        ( Fail
        , subject
            <> sentenceList (map (T.take 12) commits)
            <> ", which "
            <> isAre (length commits)
            <> " not a delivered commit."
        )

missingTests :: CheckInput -> [Target] -> [Text] -> IO [Text]
missingTests input targets names = fmap concat (mapM missingOne names)
  where
    workspace = inputWorkspace input
    missingOne name = do
      let ident = testIdent name
      if T.null ident || null targets
        then pure []
        else do
          found <- fmap or (mapM (\target -> fmap (not . null) (workspaceSearch workspace (targetRepo target) ident)) targets)
          pure [name | not found]

-- | The tests a log lists that the delivered code does not define. While a
-- delivered tree could not be read, such a test may be defined there, so
-- the check is unverified.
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
            <> sentenceList (take 8 missing)
            <> ending
        )
    )
      { checkLine = Just line
      }
  ]
  where
    (status, notDefined, ending)
      | null unread = (Fail, "does not define: ", ".")
      | otherwise = (Unverified, "that was read does not define: ", "; the delivered code of " <> sentenceList unread <> " could not be read.")
