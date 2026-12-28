-- | What the test host service is configured with: where it listens and
-- keeps its plans, what a token of the Fund must name, and the Ed25519 key
-- its results are signed with. The key file is the one thing here that is
-- secret, so it is read only when its owner alone may read it.
module Dfreview.Host.Config
  ( -- * Settings
    HostConfig (..)
  , readHostConfig
  , queueFile

    -- * The signing key
  , newSecretKey
  , writeSecretKey
  , readKeyFile
  , publicBytes
  , keyIdOf
  , base64Of
  , keyEntry
  , ensureKey
  ) where

import Control.Monad (mfilter, when)
import Crypto.Error (eitherCryptoError)
import Crypto.PubKey.Ed25519 qualified as Ed25519
import Data.Aeson (encode, object, (.=))
import Data.Base64.Types (extractBase64)
import Data.Bits ((.&.))
import Data.ByteArray qualified as ByteArray
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Lazy qualified as BL
import Data.Char (isDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Host.Plan (isCommit)
import Dfreview.Json (sha256Hex)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Posix.Files (fileMode, getFileStatus, setFileCreationMask, setFileMode)
import Text.Read (readMaybe)

-- | The service's settings.
data HostConfig = HostConfig
  { configPort :: Int
  , configData :: FilePath
  -- ^ Under it, @plans\/\<id\>@ holds one plan's body, run folder and logs.
  , configKeyFile :: FilePath
  , configKey :: Ed25519.SecretKey
  -- ^ The host's Ed25519 secret key, read and checked when the service starts.
  , configKeyPublic :: ByteString
  -- ^ The public key the secret one makes.
  , configKeyId :: Text
  -- ^ 'keyIdOf' of the public key.
  , configAudience :: Text
  , configRepositoryId :: Text
  , configOwnerId :: Text
  , configCommit :: Maybe Text
  -- ^ The commit of the bot this program was built from, which a build
  -- with Nix from a commit gives it as @DFREVIEW_TOOL_COMMIT@.
  }

-- | The id of a public key: the first 16 hex characters of the sha256 of
-- its 32 bytes, which is how @config\/test-host.json@ lists it.
keyIdOf :: ByteString -> Text
keyIdOf = T.take 16 . sha256Hex

-- | A key's bytes, in the base64 both the key file and
-- @config\/test-host.json@ hold.
base64Of :: ByteString -> Text
base64Of = extractBase64 . Base64.encodeBase64

-- | The public key of a secret key of 32 bytes, or why the bytes are not
-- one.
publicBytes :: ByteString -> Either Text ByteString
publicBytes bytes =
  case eitherCryptoError (Ed25519.secretKey bytes) of
    Left _ -> Left "the key is not the 32 bytes of an Ed25519 secret key"
    Right secret -> Right (ByteArray.convert (Ed25519.toPublic secret))

-- | The entry @config\/test-host.json@ lists a public key as.
keyEntry :: ByteString -> Text
keyEntry public =
  TE.decodeUtf8 (BL.toStrict (encode (object ["id" .= keyIdOf public, "publicKey" .= base64Of public])))

-- | The public entry of the key in a file. When the file is not there, a
-- new key is made and written first. An existing key is never replaced.
ensureKey :: FilePath -> IO Text
ensureKey path = do
  there <- doesFileExist path
  bytes <-
    if there
      then readKeyFile path
      else do
        fresh <- newSecretKey
        writeSecretKey path fresh
        pure fresh
  keyEntry <$> either (fail . T.unpack) pure (publicBytes bytes)

-- | A new Ed25519 secret key, as the 32 bytes its file holds.
newSecretKey :: IO ByteString
newSecretKey = ByteArray.convert <$> Ed25519.generateSecretKey

-- | Write a secret key file that only its owner may read.
writeSecretKey :: FilePath -> ByteString -> IO ()
writeSecretKey path bytes = do
  mask <- setFileCreationMask 0o077
  BS.writeFile path (TE.encodeUtf8 (base64Of bytes) <> "\n")
  _ <- setFileCreationMask mask
  setFileMode path 0o600

-- | The 32 secret bytes a key file holds: base64 text, in a file no one but
-- its owner may read. A file others may read is refused, not repaired.
readKeyFile :: FilePath -> IO ByteString
readKeyFile path = do
  status <- getFileStatus path
  when (fileMode status .&. 0o077 /= 0) $
    fail (path <> " is not used: group or others may read the host's key file")
  raw <- BS.readFile path
  let text = BS.filter (\byte -> byte /= 10 && byte /= 13 && byte /= 32) raw
  case Base64.decodeBase64Untyped text of
    Left problem -> fail (path <> " is not base64: " <> T.unpack problem)
    Right bytes
      | BS.length bytes == 32 -> pure bytes
      | otherwise ->
          fail
            ( path
                <> " does not hold the 32 bytes of an Ed25519 secret key: "
                <> show (BS.length bytes)
                <> " bytes"
            )

-- | One text from the environment. Without one, the service does not start.
needed :: Text -> IO Text
needed name = do
  found <- lookupEnv (T.unpack name)
  case fmap (T.strip . T.pack) found of
    Just text | not (T.null text) -> pure text
    _ -> fail (T.unpack name <> " is not set (sandbox/host/dfreview-host.env.example)")

-- | A needed text that must be a whole number, as GitHub's ids are.
neededId :: Text -> IO Text
neededId name = do
  text <- needed name
  if T.all isDigit text then pure text else fail (T.unpack name <> " is not a whole number")

-- | The port, or 8743 when the environment names none.
portOf :: IO Int
portOf = do
  found <- lookupEnv "DFREVIEW_HOST_PORT"
  case found of
    Nothing -> pure 8743
    Just text -> case readMaybe (T.unpack (T.strip (T.pack text))) of
      Just port | port >= 1 && port <= 65535 -> pure port
      _ -> fail "DFREVIEW_HOST_PORT is not a port number"

-- | The host's settings from its environment, with the key it will sign
-- results with. A missing, malformed or too-open value stops the service.
readHostConfig :: IO HostConfig
readHostConfig = do
  port <- portOf
  dataDir <- fromMaybe "/srv/dfreview/host" <$> lookupEnv "DFREVIEW_HOST_DATA"
  keyFile <- needed "DFREVIEW_HOST_KEY_FILE"
  audience <- needed "DFREVIEW_HOST_AUDIENCE"
  repositoryId <- neededId "DFREVIEW_HOST_REPOSITORY_ID"
  ownerId <- neededId "DFREVIEW_HOST_OWNER_ID"
  commit <- lookupEnv "DFREVIEW_TOOL_COMMIT"
  bytes <- readKeyFile (T.unpack keyFile)
  secret <- either (\_ -> fail "the key is not the 32 bytes of an Ed25519 secret key") pure (eitherCryptoError (Ed25519.secretKey bytes))
  let public = ByteArray.convert (Ed25519.toPublic secret) :: ByteString
  pure
    HostConfig
      { configPort = port
      , configData = dataDir
      , configKeyFile = T.unpack keyFile
      , configKey = secret
      , configKeyPublic = public
      , configKeyId = keyIdOf public
      , configAudience = audience
      , configRepositoryId = repositoryId
      , configOwnerId = ownerId
      , configCommit = mfilter isCommit (T.pack <$> commit)
      }

-- | The file the host keeps its queue in.
queueFile :: HostConfig -> FilePath
queueFile config = configData config </> "plans" </> "queue.json"
