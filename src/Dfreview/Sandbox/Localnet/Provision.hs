-- | What a run needs to use a LocalNet: the tokens of its users, the test
-- parties that @sandbox\/localnet\/provision.sh@ creates and reports, and
-- the @localnet.env@ file that a run on LocalNet reads. Everything here is
-- pure, so it is tested without a host.
--
-- LocalNet's participants and validator apps accept HS256 tokens signed
-- with the public development secret @unsafe@. Such a token protects
-- nothing, so the logs and @localnet.env@ may hold it.
module Dfreview.Sandbox.Localnet.Provision
  ( jwt
  , provisionEnv
  , Provisioned (..)
  , parseProvision
  , testParties
  , localnetEnv
  , localnetVariables
  , bareAddresses
  , licensingPackage
  ) where

import Crypto.Hash.Algorithms (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac)
import Data.Aeson (Series, (.=))
import Data.Aeson.Encoding (encodingToLazyByteString, pairs)
import Data.Base64.Types (extractBase64)
import Data.ByteArray qualified as BA
import Data.ByteString (ByteString)
import Data.ByteString.Base64.URL (encodeBase64Unpadded)
import Data.ByteString.Lazy qualified as BL
import Data.Char (isAlphaNum, isDigit)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

-- | An HS256 token for a LocalNet user, with LocalNet's audience and no
-- expiry. The members keep the order they are written in, so the token of
-- a user is the same text every time.
jwt :: Text -> Text
jwt user = signed <> "." <> b64url (BA.convert (hmac ("unsafe" :: ByteString) (TE.encodeUtf8 signed) :: HMAC SHA256))
  where
    signed = part ("alg" .= ("HS256" :: Text) <> "typ" .= ("JWT" :: Text)) <> "." <> part claims
    claims = "sub" .= user <> "aud" .= audience
    part :: Series -> Text
    part = b64url . BL.toStrict . encodingToLazyByteString . pairs
    b64url :: ByteString -> Text
    b64url = extractBase64 . encodeBase64Unpadded

-- | The audience LocalNet's participants and validator apps accept.
audience :: Text
audience = "https://canton.network.global"

-- | The participants' admin.
adminUser :: Text
adminUser = "ledger-api-user"

-- | The users provisioning acts as, by the name its variables use: the
-- participants' admin, the three validator operators and 'testUsers'.
users :: [(Text, Text)]
users =
  [ ("ADMIN", adminUser)
  , ("APP_PROVIDER", "app-provider")
  , ("APP_USER", "app-user")
  , ("SV", "sv")
  ]
    <> testUsers

-- | The users of the test parties: Alice and Bob with a wallet, and Carol
-- without one.
testUsers :: [(Text, Text)]
testUsers = [("ALICE", "alice"), ("BOB", "bob"), ("CAROL", "carol")]

-- | The environment of the probe and provisioning containers: one token
-- for each user, as @LN_JWT_\<NAME\>@.
provisionEnv :: [(Text, Text)]
provisionEnv = [("LN_JWT_" <> name, jwt user) | (name, user) <- users]

-- | What provisioning made.
data Provisioned = Provisioned
  { provisionedParties :: Map Text Text
  -- ^ The party id of each of 'testParties'.
  , provisionedSynchronizer :: Text
  -- ^ The synchronizer the app-provider party is on.
  }
  deriving stock (Eq, Show)

-- | The parties provisioning must report for a LocalNet to be usable.
testParties :: [Text]
testParties = ["dso", "app_provider", "app_user", "sv", "alice", "bob", "carol"]

-- | What @provision.sh@ printed, as data, or why the LocalNet cannot be
-- used: the step that failed, a party it did not report, or an output
-- that stops before its last line. A value that is not a plain id is not
-- taken, since it ends up in a file that a shell reads.
parseProvision :: Text -> Either Text Provisioned
parseProvision out
  | failure : _ <- mapMaybe (T.stripPrefix "failed ") rows = Left ("provisioning failed: " <> T.take 200 failure)
  | not finished = Left "provisioning did not finish"
  | missing : _ <- [name | name <- testParties, not (Map.member name parties)] = Left ("provisioning reported no party id for " <> missing)
  | otherwise = case synchronizers of
      synchronizer : _ -> Right Provisioned{provisionedParties = parties, provisionedSynchronizer = synchronizer}
      [] -> Left "provisioning reported no synchronizer id"
  where
    rows = map T.strip (T.lines out)
    parties = Map.fromList [(name, ident) | ["party", name, ident] <- map T.words rows, plainId ident]
    synchronizers = [ident | ["synchronizer", ident] <- map T.words rows, plainId ident]
    finished = or [True | ["done", seconds, "s"] <- map T.words rows, T.all (\c -> isDigit c || c == '.') seconds]

-- | Whether a value is an id as LocalNet writes one: a party id
-- (@hint::fingerprint@) or a synchronizer id.
plainId :: Text -> Bool
plainId ident = not (T.null ident) && T.length ident <= 300 && T.all (\c -> isAlphaNum c || c `elem` ("_.:@+=-" :: String)) ident

-- | The text of @localnet.env@ for a run on LocalNet: the endpoints as a
-- run sees them through its loopback forwarders, the party ids, the users
-- of the test parties, the tokens, where a client with client credentials
-- fetches the admin's token, and the name of the package that provisioning
-- uploads. The variables are @LOCALNET_*@ and the @CANTON_*@ names that the
-- Rust SDK's @canton_core::localnet@ reads. The lines are plain
-- @NAME=value@, for a shell (@set -a; . localnet.env@). The number sign of
-- the package's name starts no comment there, since it stands inside a word.
localnetEnv :: Text -> Provisioned -> Text
localnetEnv version provisioned =
  T.unlines
    ( ("# written by the test environment for Splice LocalNet " <> version <> "; the tokens are made from LocalNet's public secret")
        : [name <> "=" <> value | (name, value) <- variablesOf version provisioned]
    )

-- | The licensing package of cn-quickstart that provisioning uploads, as the
-- Ledger API refers to a package by its name.
licensingPackage :: Text
licensingPackage = "#quickstart-licensing"

-- | The names @localnet.env@ defines, which a run on LocalNet may give to
-- a variable of its own (@request_run@'s @env@).
localnetVariables :: [Text]
localnetVariables = map fst unprovisioned

-- | Those of 'localnetVariables' that hold a host and a port without
-- @http:\/\/@, as the Rust SDK reads them. Many clients refuse such an
-- address.
bareAddresses :: [Text]
bareAddresses = [name | (name, value) <- unprovisioned, "localhost:" `T.isPrefixOf` value]

-- | The variables of @localnet.env@ with nothing in those that wait for the
-- LocalNet: its version, its synchronizer and its parties.
unprovisioned :: [(Text, Text)]
unprovisioned = variablesOf "" Provisioned{provisionedParties = Map.empty, provisionedSynchronizer = ""}

variablesOf :: Text -> Provisioned -> [(Text, Text)]
variablesOf version provisioned = variables
  where
    admin = jwt adminUser
    party name = Map.findWithDefault "" name (provisionedParties provisioned)
    variables =
      [ ("LOCALNET_VERSION", version)
      , ("LOCALNET_DSO_PARTY", party "dso")
      , ("LOCALNET_SYNCHRONIZER_ID", provisionedSynchronizer provisioned)
      , ("LOCALNET_LICENSING_PACKAGE", licensingPackage)
      ]
        <> [("LOCALNET_" <> T.toUpper name <> "_PARTY", party name) | name <- drop 1 testParties]
        <> [ ("LOCALNET_ADMIN_TOKEN", admin)
           , ("LOCALNET_APP_PROVIDER_WALLET_TOKEN", jwt "app-provider")
           , ("LOCALNET_APP_USER_WALLET_TOKEN", jwt "app-user")
           , ("LOCALNET_SV_WALLET_TOKEN", jwt "sv")
           ]
        <> [("LOCALNET_" <> name <> suffix, value) | (name, user) <- testUsers, (suffix, value) <- [("_USER", user), ("_TOKEN", jwt user)]]
        <> [ ("LOCALNET_ISSUER_URL", "http://localhost:3980")
           , ("LOCALNET_TOKEN_URL", "http://localhost:3980/token")
           , ("LOCALNET_CLIENT_ID", adminUser)
           , ("LOCALNET_CLIENT_SECRET", "unsafe")
           , ("LOCALNET_AUDIENCE", audience)
           , ("LOCALNET_APP_PROVIDER_GRPC_URL", "http://localhost:3901")
           , ("LOCALNET_APP_PROVIDER_JSON_API_URL", "http://localhost:3975")
           , ("LOCALNET_APP_PROVIDER_ADMIN_API_URL", "http://localhost:3902")
           , ("LOCALNET_APP_PROVIDER_VALIDATOR_URL", "http://localhost:3903")
           , ("LOCALNET_APP_USER_GRPC_URL", "http://localhost:2901")
           , ("LOCALNET_APP_USER_JSON_API_URL", "http://localhost:2975")
           , ("LOCALNET_APP_USER_VALIDATOR_URL", "http://localhost:2903")
           , ("LOCALNET_SV_JSON_API_URL", "http://localhost:4975")
           , ("LOCALNET_SCAN_URL", "http://scan.localhost:4000")
           , ("LOCALNET_REGISTRY_URL", "http://scan.localhost:4000")
           , ("CANTON_GRPC_LEDGER_API_URL", "localhost:3901")
           , ("CANTON_JSON_LEDGER_API_URL", "http://localhost:3975")
           , ("CANTON_APP_PROVIDER_JWT", admin)
           , ("CANTON_APP_PROVIDER_PARTY", party "app_provider")
           , ("CANTON_APP_USER_GRPC_LEDGER_API_URL", "localhost:2901")
           , ("CANTON_APP_USER_JSON_LEDGER_API_URL", "http://localhost:2975")
           , ("CANTON_APP_USER_JWT", admin)
           , ("CANTON_APP_USER_PARTY", party "app_user")
           , ("CANTON_SV_JWT", admin)
           , ("CANTON_SV_PARTY", party "sv")
           ]
