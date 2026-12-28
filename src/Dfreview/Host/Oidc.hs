-- | The token that comes with a plan for the test host: a GitHub Actions
-- OIDC token of the Fund's sandbox job.
--
-- The @jose@ library reads the token and GitHub's published keys, checks
-- the RS256 signature, and checks the token's times. This module adds what
-- is the host's own: every claim the host relies on is held to a fixed
-- value. The audience names the sha256 of the plan's body, so one token is
-- good for one plan.
module Dfreview.Host.Oidc
  ( -- * What a token must name
    Expected (..)

    -- * Checking a token
  , planAudience
  , Claims (..)
  , verifyToken
  ) where

import Control.Lens (lens, preview, review, set, view)
import Control.Monad (when)
import Crypto.JOSE (Error (..), JWKSet)
import Crypto.JOSE.JWA.JWS (Alg (RS256))
import Crypto.JOSE.JWS (algorithms)
import Crypto.JWT
  ( Audience (..)
  , ClaimsSet
  , HasClaimsSet (..)
  , JWTError (..)
  , SignedJWT
  , StringOrURI
  , allowedSkew
  , claimAud
  , claimExp
  , claimIss
  , claimSub
  , decodeCompact
  , defaultJWTValidationSettings
  , issuerPredicate
  , stringOrUri
  , verifyJWTAt
  )
import Data.Aeson (FromJSON (..), Value (..), withObject, (.:))
import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, UTCTime)

-- | How far the host's clock and GitHub's may differ, in seconds.
skew :: NominalDiffTime
skew = 60

-- | What a token must name, from the host's settings and the plan it came
-- with. The audience, the run and the attempt change per plan; the rest
-- never.
data Expected = Expected
  { expectedIssuer :: Text
  -- ^ GitHub's token issuer, or an enterprise's own issuer under it.
  , expectedAudience :: Text
  -- ^ The host's audience; a token's audience is 'planAudience' of it and
  -- the sha256 of the plan's body.
  , expectedPlanSha256 :: Text
  -- ^ The sha256 of the plan's body that came with the token.
  , expectedRepository :: Text
  , expectedRepositoryId :: Text
  , expectedOwnerId :: Text
  , expectedRun :: Int
  , expectedAttempt :: Int
  }
  deriving stock (Eq, Show)

-- | The audience of a plan's token: the host's audience and the sha256 of
-- the plan's body.
planAudience :: Text -> Text -> Text
planAudience audience bodySha256 = audience <> "/plan/sha256:" <> bodySha256

-- | What the host keeps of a token that passed.
data Claims = Claims
  { claimsAudience :: Text
  , claimsSubject :: Text
  , claimsSha :: Text
  -- ^ The commit the run's workflow file was at.
  , claimsRunId :: Text
  , claimsRunAttempt :: Text
  }
  deriving stock (Eq, Show)

-- | The claims of a GitHub Actions token: the ones every JWT may have, and
-- those of GitHub's own that the host holds to fixed values. A token
-- without one of GitHub's, or with one that is not a string, does not
-- parse.
data GitHubClaims = GitHubClaims
  { githubRegistered :: ClaimsSet
  , githubRepository :: Text
  , githubRepositoryId :: Text
  , githubOwnerId :: Text
  , githubRef :: Text
  , githubWorkflowRef :: Text
  , githubEnvironment :: Text
  , githubEvent :: Text
  , githubRunner :: Text
  , githubRunId :: Text
  , githubRunAttempt :: Text
  , githubSha :: Text
  }

instance HasClaimsSet GitHubClaims where
  claimsSet = lens githubRegistered (\claims registered -> claims{githubRegistered = registered})

instance FromJSON GitHubClaims where
  parseJSON = withObject "the claims of a GitHub Actions token" $ \o -> do
    registered <- parseJSON (Object o)
    repository <- o .: "repository"
    repositoryId <- o .: "repository_id"
    ownerId <- o .: "repository_owner_id"
    ref <- o .: "ref"
    workflowRef <- o .: "workflow_ref"
    environment <- o .: "environment"
    event <- o .: "event_name"
    runner <- o .: "runner_environment"
    runId <- o .: "run_id"
    runAttempt <- o .: "run_attempt"
    sha <- o .: "sha"
    pure
      GitHubClaims
        { githubRegistered = registered
        , githubRepository = repository
        , githubRepositoryId = repositoryId
        , githubOwnerId = ownerId
        , githubRef = ref
        , githubWorkflowRef = workflowRef
        , githubEnvironment = environment
        , githubEvent = event
        , githubRunner = runner
        , githubRunId = runId
        , githubRunAttempt = runAttempt
        , githubSha = sha
        }

-- | A token the host does not accept, with the reason.
refuse :: Text -> Either Text a
refuse = Left

-- | Checks a token's signature, its times and every claim the host relies
-- on, against the keys GitHub publishes and what the host and the plan
-- require. The audience it asks for names the SHA-256 of the body that the
-- caller read, so a token that passes is for this plan and no other.
--
-- Only RS256 is accepted. Any key of the set may have signed the token:
-- the library tries each, and does not go by the key the header names.
verifyToken :: Expected -> JWKSet -> UTCTime -> Text -> Either Text Claims
verifyToken x keys now token = do
  when (T.length token > 16384) $ refuse "the token is too long"
  audience <- named "audience" wantedAudience
  issuer <- named "issuer" (expectedIssuer x)
  let settings =
        set algorithms (Set.singleton RS256)
          . set allowedSkew skew
          . set issuerPredicate (== issuer)
          $ defaultJWTValidationSettings (== audience)
  let decoded = decodeCompact (BL.fromStrict (TE.encodeUtf8 token)) :: Either JWTError SignedJWT
  claims <- first (refusal x) (decoded >>= verifyJWTAt settings keys now)
  -- The library checks the issuer, the audience and the expiry only where
  -- the token has them, so the host asks for each.
  when (view claimIss claims /= Just issuer) $ refuse ("the token's issuer is not " <> expectedIssuer x)
  when (view claimAud claims /= Just (Audience [audience])) $ refuse "the token's audience is not this plan's"
  when (isNothing (view claimExp claims)) $ refuse "the token has no expiry"
  subject <- maybe (refuse "the token's sub is not a string") (Right . review stringOrUri) (view claimSub claims)
  let must claim wanted why = when (claim claims /= wanted) $ refuse why
  must githubRepository (expectedRepository x) "the token is not of the Fund's repository"
  must githubRepositoryId (expectedRepositoryId x) "the token's repository id is not the Fund repository's"
  must githubOwnerId (expectedOwnerId x) "the token's repository owner id is not the Fund's"
  must githubRef "refs/heads/main" "the token's ref is not refs/heads/main"
  must githubWorkflowRef workflow ("the token's workflow is not " <> workflow)
  must githubEnvironment "dfreview-sandbox" "the token's environment is not dfreview-sandbox"
  must githubEvent "workflow_dispatch" "the token is not from a dispatched run"
  must githubRunner "github-hosted" "the token is not from a GitHub-hosted runner"
  must githubRunId (T.pack (show (expectedRun x))) "the token is for another run than the plan"
  must githubRunAttempt (T.pack (show (expectedAttempt x))) "the token is for another attempt of the run than the plan"
  pure
    Claims
      { claimsAudience = wantedAudience
      , claimsSubject = subject
      , claimsSha = githubSha claims
      , claimsRunId = githubRunId claims
      , claimsRunAttempt = githubRunAttempt claims
      }
  where
    wantedAudience = planAudience (expectedAudience x) (expectedPlanSha256 x)
    -- Another workflow on main may use the environment too, so the token
    -- must be the review workflow's, installed where its template says.
    workflow = expectedRepository x <> "/.github/workflows/dfreview-review.yml@refs/heads/main"
    -- a text as a token names an issuer or an audience
    named :: Text -> Text -> Either Text StringOrURI
    named what text = maybe (refuse ("the host's " <> what <> " is not one a token can name")) Right (preview stringOrUri text)

-- | Why the library did not accept a token, in the host's words.
refusal :: Expected -> JWTError -> Text
refusal x = \case
  JWTExpired -> "the token has expired"
  JWTNotYetValid -> "the token is not valid yet"
  JWTIssuedAtFuture -> "the token says it was issued in the future"
  JWTNotInIssuer -> "the token's issuer is not " <> expectedIssuer x
  JWTNotInAudience -> "the token's audience is not this plan's"
  JWTClaimsSetDecodeError why -> "the token's claims are not those of a GitHub Actions run: " <> T.pack why
  JWSError problem -> case problem of
    JWSInvalidSignature -> "the token's signature does not verify"
    JWSNoValidSignatures -> "the token's signature does not verify"
    JWSNoSignatures -> "the token has no signature"
    NoUsableKeys -> "GitHub's key set has no key that could have signed the token"
    AlgorithmNotImplemented -> otherAlgorithm
    AlgorithmMismatch _ -> otherAlgorithm
    JWSCritUnprotected -> "the token has critical header parameters"
    CompactDecodeError _ -> "the token is not a JWT: three base64url parts"
    JSONDecodeError _ -> "the token's header or payload is not the JSON a JWT holds"
    other -> "the token could not be checked: " <> T.pack (show other)
  where
    otherAlgorithm = "the token is signed with another algorithm; only RS256 is accepted"
