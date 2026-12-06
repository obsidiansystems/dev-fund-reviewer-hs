-- | The keys GitHub signs its Actions tokens with: read from the set it
-- publishes, and kept for an hour.
module Dfreview.Host.Oidc.Keys
  ( JWKSet
  , jwksOf
  , fetchJwks
  , JwksCache
  , newJwksCache
  , cachedJwks
  ) where

import Crypto.JOSE (JWKSet)
import Data.Aeson (eitherDecodeStrict')
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import Dfreview.Http (Http (..), Response (..), httpGet)

-- | How long a fetched set of keys is kept.
cacheHours :: NominalDiffTime
cacheHours = 3600

-- | GitHub's key set, from the JSON it publishes.
jwksOf :: ByteString -> Either Text JWKSet
jwksOf = first T.pack . eitherDecodeStrict'

-- | GitHub's signing keys, from @\<issuer\>\/.well-known\/jwks@.
fetchJwks :: Http -> Text -> IO (Either Text JWKSet)
fetchJwks http issuer = do
  outcome <- httpGet http (issuer <> "/.well-known/jwks")
  pure $ case outcome of
    Left problem -> Left ("GitHub's keys could not be read: " <> problem)
    Right response
      | responseStatus response /= 200 ->
          Left ("GitHub's key set answered " <> T.pack (show (responseStatus response)))
      | otherwise -> jwksOf (responseBody response)

-- | GitHub's keys, fetched again no more than once an hour. When a fetch
-- fails, the host keeps the keys it has until the hour is over.
data JwksCache = JwksCache
  { cacheHttp :: Http
  , cacheIssuer :: Text
  , cacheRef :: IORef (Maybe (UTCTime, JWKSet))
  }

-- | An empty cache of an issuer's signing keys.
newJwksCache :: Http -> Text -> IO JwksCache
newJwksCache http issuer = do
  ref <- newIORef Nothing
  pure JwksCache{cacheHttp = http, cacheIssuer = issuer, cacheRef = ref}

-- | The keys GitHub publishes, from the cache when it holds a set younger
-- than an hour.
cachedJwks :: JwksCache -> UTCTime -> IO (Either Text JWKSet)
cachedJwks cache now = do
  held <- readIORef (cacheRef cache)
  case held of
    Just (fetchedAt, keys) | diffUTCTime now fetchedAt < cacheHours -> pure (Right keys)
    _ -> do
      fresh <- fetchJwks (cacheHttp cache) (cacheIssuer cache)
      either (const (pure fresh)) (\keys -> writeIORef (cacheRef cache) (Just (now, keys)) >> pure fresh) fresh
