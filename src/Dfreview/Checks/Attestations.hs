-- | AT-ATTEST and AT-TRACE. An attestation the report links is read from
-- GitHub to see whether the account the report names posted it. A posted
-- test log is held to the delivered commits and to the tests the delivered
-- code defines.
module Dfreview.Checks.Attestations
  ( Attestation (..)
  , findAttestations
  , attestationChecks
  ) where

import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.Trace (logCommits, logTests, looksLikeTestLog, testIdent)
import Dfreview.Checks.Url (LinkKind (..), classifyLink)
import Dfreview.Config (Rules, check)
import Dfreview.GitHub (Comment (..), GhError (..), Issue (..), Pull (..), describeError, getIssue, getPull, ghGet)
import Dfreview.Markdown (Link (..), codeBlocks, links, ownText)
import Dfreview.Regex (Regex, allCaptures, matches, regex, regexI)
import Dfreview.Text (sentenceList)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Milestone (Context (..), ReportComment (..), Target (..))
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

-- | The links of a report that read as an attestation: a GitHub issue, pull
-- request or comment, in a sentence or under a label about attestation,
-- testimonial, endorsement, confirmation, feedback or a letter of support,
-- naming the account that gave it.
findAttestations :: Text -> [Link] -> [Attestation]
findAttestations text = nub . concatMap mapMaybeAttestation . filter linkedItem
  where
    linkedItem link = isItemLink (classifyLink (linkUrl link))
    mapMaybeAttestation link =
      case namedLogin (contextOf link) of
        Just login
          | matches attestationWords (contextOf link) ->
              [Attestation (linkUrl link) login (linkLine link)]
        _ -> []
    contextOf link = linkLabel link <> " " <> lineAt text (linkLine link)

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

lineAt :: Text -> Int -> Text
lineAt text number =
  case drop (max 0 (number - 1)) (T.splitOn "\n" text) of
    (line : _) -> line
    [] -> ""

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
      ( finding input "AT-ATTEST" attestation Unverified "the comment could not be read: GitHub does not have it" )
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

-- | The test logs of the delivery report: a fenced block that reads as test
-- output, held to the delivered commits and to the delivered test code.
traceChecks :: CheckInput -> IO [Check]
traceChecks input =
  fmap concat
    ( mapM
        (traceCheck input)
        [ (blockLine, blockText)
        | comment <- contextDelivery (inputContext input)
        , (blockLine, blockText) <- codeBlocks (ownText (reportBody comment))
        , looksLikeTestLog blockText
        ]
    )

traceCheck :: CheckInput -> (Int, Text) -> IO [Check]
traceCheck input (blockLine, blockText) = do
  let targets = contextTargets (inputContext input)
      commits = logCommits blockText
      commitCheck = commitVerdict (inputRules input) blockLine targets commits
      testNames = take 50 (logTests blockText)
  missing <- missingTests input targets testNames
  pure (commitCheck : missingCheck (inputRules input) blockLine missing)

commitVerdict :: Rules -> Int -> [Target] -> [Text] -> Check
commitVerdict rules line targets commits
  | null commits =
      (check rules "AT-TRACE" Unverified "Test log" "The posted test log names no commit.")
        { checkLine = Just line
        }
  | any delivered commits =
      ( check
          rules
          "AT-TRACE"
          Pass
          "Test log"
          ("The test log names commit " <> T.take 12 (firstOf commits) <> ", which is a delivered commit.")
      )
        { checkLine = Just line
        }
  | otherwise =
      ( check
          rules
          "AT-TRACE"
          Fail
          "Test log"
          ( "The test log names "
              <> sentenceList (map (T.take 12) commits)
              <> ", which "
              <> (if length commits == 1 then "is" else "are")
              <> " not a delivered commit."
          )
      )
        { checkLine = Just line
        }
  where
    delivered sha = any (\target -> T.toLower sha `T.isPrefixOf` T.toLower (targetSha target)) targets
    firstOf (commit : _) = commit
    firstOf [] = ""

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

missingCheck :: Rules -> Int -> [Text] -> [Check]
missingCheck _ _ [] = []
missingCheck rules line missing =
  [ ( check
        rules
        "AT-TRACE"
        Fail
        "Test names"
        ( "The test log names tests that the delivered code does not define: "
            <> sentenceList (take 8 missing)
            <> "."
        )
    )
      { checkLine = Just line
      }
  ]
