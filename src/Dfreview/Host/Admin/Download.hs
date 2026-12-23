-- | Downloading a large file and computing its SHA-256 as it arrives.
-- Only HTTPS is used, including for every redirect on the way.
module Dfreview.Host.Admin.Download
  ( download
  , fileSha256
  ) where

import Control.Exception (SomeException, evaluate, throwIO, try)
import Crypto.Hash (Context, Digest, SHA256, hashFinalize, hashInit, hashUpdate, hashlazy)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Text (failureLine)
import Network.HTTP.Client qualified as Client
import Network.HTTP.Client.TLS (newTlsManagerWith, tlsManagerSettings)
import Network.HTTP.Types (statusCode)
import System.IO (Handle, IOMode (..), withBinaryFile)
import System.Timeout (timeout)

-- | Download an address into a file. The result is the SHA-256 of the
-- bytes written, in hexadecimal, and their number. The whole download may
-- take an hour at most.
download :: Text -> FilePath -> IO (Either Text (Text, Integer))
download url path
  | not ("https://" `T.isPrefixOf` url) = pure (Left ("not an https address: " <> url))
  | otherwise = do
      manager <-
        newTlsManagerWith
          tlsManagerSettings
            { Client.managerModifyRequest = httpsOnly
            , Client.managerResponseTimeout = Client.responseTimeoutMicro 60_000_000
            }
      outcome <- try $ do
        request <- Client.parseRequest (T.unpack url)
        timeout (3600 * 1_000_000) (Client.withResponse request manager save)
      pure $ case outcome of
        Left (problem :: SomeException) -> Left ("could not download " <> url <> ": " <> failureLine problem)
        Right Nothing -> Left ("the download of " <> url <> " took longer than an hour")
        Right (Just result) -> result
  where
    save response = case statusCode (Client.responseStatus response) of
      200 -> withBinaryFile path WriteMode (\file -> Right <$> copy (Client.responseBody response) file hashInit 0)
      status -> pure (Left (url <> " answered HTTP " <> T.pack (show status)))

-- | Refuse a request that is not HTTPS. The HTTP client calls this for the
-- first request and for each redirect.
httpsOnly :: Client.Request -> IO Client.Request
httpsOnly request
  | Client.secure request = pure request
  | otherwise = throwIO (userError "refusing a redirect to an address that is not https")

-- | Copy a response body to a file piece by piece, hashing each piece.
copy :: Client.BodyReader -> Handle -> Context SHA256 -> Integer -> IO (Text, Integer)
copy body file context written = do
  piece <- Client.brRead body
  if BS.null piece
    then pure (hex (hashFinalize context), written)
    else do
      BS.hPut file piece
      copy body file (hashUpdate context piece) (written + fromIntegral (BS.length piece))

-- | The SHA-256 of a file, in hexadecimal, read without loading the whole
-- file into memory.
fileSha256 :: FilePath -> IO Text
fileSha256 path = BL.readFile path >>= evaluate . hex . hashlazy

hex :: Digest SHA256 -> Text
hex = T.pack . show
