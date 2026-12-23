-- | The plan that comes to the test host over HTTPS: what to run, for
-- which run of the Fund's repository, with the artifacts the sandbox job
-- reads, each as its exact text and the digest the job gave it.
module Dfreview.Host.Plan
  ( -- * The body of a plan
    ArtifactText (..)
  , PlanBody (..)
  , parseBody
  , planIdOf
  , digestOf
  , isHex

    -- * The commit of the bot that made a plan
  , planCommit
  , commitRefusal
  , isCommit
  ) where

import Data.Aeson (FromJSON (..), Value, decodeStrict', eitherDecodeStrict', withObject, withScientific, (.:))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Json (sha256Hex)

-- | One artifact of a plan: its text, byte for byte as its job wrote it,
-- and the digest that job gave as its output.
data ArtifactText = ArtifactText
  { artifactSha256 :: Text
  , artifactText :: Text
  }
  deriving stock (Eq, Show)

-- | A whole number, at least one and at most the cap: an issue, a run or
-- an attempt of the Fund's repository. JSON may write one with a plain
-- @1@ or an @1.0@.
wholeMember :: (Int -> Parser a) -> String -> Int -> Value -> Parser a
wholeMember to name cap = withScientific ("a whole number for " <> name) $ \number ->
  case toBoundedInteger number :: Maybe Int of
    Just n | n >= 1 && n <= cap -> to n
    _ -> fail (name <> " is not a whole number from 1 to " <> show cap)

-- | One artifact, given as its digest and its text.
artifactMember :: String -> Int -> Value -> Parser ArtifactText
artifactMember name maxBytes = withObject (name <> " as its sha256 and its text") $ \o -> do
  sha <- o .: "sha256"
  text <- o .: "text"
  checkArtifact name maxBytes ArtifactText{artifactSha256 = sha, artifactText = text}

-- | The digest is a 64-hex one, the text is not longer than the plan may
-- be, and the text has the digest its job gave.
checkArtifact :: String -> Int -> ArtifactText -> Parser ArtifactText
checkArtifact name maxBytes artifact
  | not (isHex 64 (artifactSha256 artifact)) = fail (name <> " is not given as a 64-hex sha256 and its text")
  | T.length (artifactText artifact) > maxBytes =
      fail (name <> " is longer than the " <> show maxBytes <> " characters a plan carries")
  | sha256Hex (TE.encodeUtf8 (artifactText artifact)) /= artifactSha256 artifact =
      fail (name <> " does not have the digest its job gave")
  | otherwise = pure artifact

-- | Whether a text is this many hex characters, in lower case.
isHex :: Int -> Text -> Bool
isHex count text = T.length text == count && T.all (`elem` ("0123456789abcdef" :: String)) text

-- | The body of a plan, as the sandbox job sends it. The host stores and
-- runs the three artifacts only once the token has passed, and each text
-- carries the digest the job that wrote it published.
data PlanBody = PlanBody
  { bodyIssue :: Int
  , bodyRun :: Int
  , bodyAttempt :: Int
  , bodyStart :: ArtifactText
  , bodyChecks :: ArtifactText
  , bodyQueued :: ArtifactText
  }

instance FromJSON PlanBody where
  parseJSON = withObject "a plan" $ \o -> do
    issue <- o .: "issue" >>= wholeMember pure "the plan's issue" 9_999_999
    run <- o .: "run" >>= wholeMember pure "the plan's run" maxBound
    attempt <- o .: "attempt" >>= wholeMember pure "the plan's attempt" 999_999
    artifacts <- o .: "artifacts"
    start <- artifacts .: "start" >>= artifactMember "start.json" 1_000_000
    checks <- artifacts .: "checks" >>= artifactMember "checks.json" 4_000_000
    queued <- artifacts .: "queued" >>= artifactMember "queued.json" 1_000_000
    pure PlanBody{bodyIssue = issue, bodyRun = run, bodyAttempt = attempt, bodyStart = start, bodyChecks = checks, bodyQueued = queued}

-- | Parses a plan's body and checks it: the sandbox job's fields, its
-- numbers in range, and each artifact's text with the digest its job gave.
parseBody :: ByteString -> Either Text PlanBody
parseBody bytes =
  either (Left . T.pack) Right (eitherDecodeStrict' bytes)

-- | The id of a plan: the first 32 hex characters of the sha256 of its
-- body's bytes. The same bytes give the same plan the same id, so a retry
-- of one request finds the plan the host took for the first.
planIdOf :: ByteString -> Text
planIdOf = T.take 32 . sha256Hex

-- | The digest of one artifact, for a test that builds a plan.
digestOf :: ArtifactText -> Text
digestOf = artifactSha256

-- | The commit of the bot that made a plan, as its @start.json@ names it.
-- Nothing when it names none.
planCommit :: PlanBody -> Maybe Text
planCommit body = do
  start <- decodeStrict' (TE.encodeUtf8 (artifactText (bodyStart body)))
  commit <- parseMaybe (withObject "start.json" (\o -> o .: "bot" >>= (.: "commit"))) start
  if isCommit commit then Just commit else Nothing

-- | Why the host does not take a plan of this commit, or nothing when it
-- is the host's own.
--
-- A plan carries no commands: the host works them out from the plan with
-- its own code. A host at another commit than the bot that made the plan
-- could work out other commands than the review expects, so the host takes
-- only plans of the commit it was built from. The Fund pins that commit
-- for the jobs, so the host is then at the pinned commit too. The plan's
-- commit is in @start.json@, whose digest the plan's token covers.
commitRefusal :: Maybe Text -> Maybe Text -> Maybe Text
commitRefusal own planned = case (own, planned) of
  (Nothing, _) -> Just "This test host does not know which commit of the bot it was built from, so it takes no plan."
  (_, Nothing) -> Just "The plan's start.json does not name the commit of the bot that made it."
  (Just here, Just there)
    | here == there -> Nothing
    | otherwise -> Just ("The plan was made by the bot at commit " <> there <> ", and this test host was built from commit " <> here <> ".")

-- | Whether a text is a full commit id: 40 hex characters.
isCommit :: Text -> Bool
isCommit = isHex 40
