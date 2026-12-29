-- | Reading the web. A delivery report can link anything, so a read has a
-- byte cap, a time limit, and refuses addresses that are not public: a
-- link must not make the bot read from its own runner or a private network.
module Dfreview.Http
  ( Http (..)
  , newHttp
  , Response (..)
  , textAnswer
  , httpGet
  , httpGetWith
  , redirectTarget
  , readAddress
  , plainAddress
  , addressAt
  , escapedPart
  , escapedPath
  , isPublicAddress
  ) where

import Control.Exception (SomeException, try)
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word16, Word32, Word8)
import Dfreview.Checks.Url (pathParts)
import Dfreview.GitHub (logResent, retryStatuses, retrying, statusIn)
import Dfreview.Text (failureLine)
import GHC.Clock (getMonotonicTime)
import Network.HTTP.Client qualified as Client
import Network.HTTP.Client.TLS (newTlsManagerWith, tlsManagerSettings)
import Network.HTTP.Types (Header, hLocation, statusCode)
import Network.HTTP.Types.URI (urlEncode)
import Network.Socket (AddrInfo (..), SockAddr (..), defaultHints, getAddrInfo, hostAddress6ToTuple, hostAddressToTuple)
import Network.URI (URI (..), escapeURIString, isAllowedInURI, normalizeEscape, normalizePathSegments, parseURI, parseURIReference, relativeTo, uriToString)
import System.Timeout (timeout)

data Http = Http
  { httpManager :: Client.Manager
  , httpAddresses :: Text -> IO [SockAddr]
  -- ^ The addresses that a host name resolves to.
  , httpMaxBytes :: Int
  -- ^ Bytes read of one answer; the rest is dropped and 'responseCut' is set.
  , httpSeconds :: Int
  -- ^ The longest one read takes, from its first request to the last byte
  -- of the answer, every redirect and every wait for a new try included. A
  -- slow name lookup is not cut.
  }

-- | A client whose every read ends after 20 seconds.
newHttp :: Int -> IO Http
newHttp maxBytes = do
  manager <- newTlsManagerWith tlsManagerSettings{Client.managerResponseTimeout = Client.responseTimeoutMicro 20_000_000}
  pure Http{httpManager = manager, httpAddresses = addressesOf, httpMaxBytes = maxBytes, httpSeconds = 20}

data Response = Response
  { responseStatus :: Int
  , responseBody :: ByteString
  , responseCut :: Bool
  , responseUrl :: Text
  -- ^ The address that answered, after redirects.
  , responseContentType :: Text
  }
  deriving stock (Eq, Show)

-- | An answer with this text in place of what it held.
textAnswer :: Text -> Response -> Response
textAnswer text answer = answer{responseBody = TE.encodeUtf8 text, responseContentType = "text/plain; charset=utf-8"}

-- | GET an address, following redirects by hand.
httpGet :: Http -> Text -> IO (Either Text Response)
httpGet http = httpGetWith http []

-- | The statuses after which a download from GitHub is sent again: those of
-- a read of its API, and 429, by which it says that it was asked too often.
downloadRetryStatuses :: [Int]
downloadRetryStatuses = 429 : retryStatuses

-- | GET an address. Redirects are followed by hand, at most five, so that
-- every hop is held to a public address. Each hop is sent again after each
-- of the waits, in seconds, as 'retrying' says; only a download from GitHub
-- is given any. One deadline, 'httpSeconds' after the first request, ends
-- every hop, every wait and the body.
httpGetWith :: Http -> [Int] -> Text -> IO (Either Text Response)
httpGetWith http waits address = do
  started <- getMonotonicTime
  go (started + fromIntegral (httpSeconds http)) (5 :: Int) address
  where
    go deadline hops url = case getRequest url of
      Nothing -> pure (Left ("not an address: " <> url))
      Just request -> do
        public <- isPublicHost http (TE.decodeUtf8 (Client.host request))
        if not public
          then pure (Left ("the address is not a public one: " <> url))
          else do
            let request' =
                  request
                    { Client.redirectCount = 0
                    , Client.requestHeaders = [("User-Agent", "dev-fund-reviewer")]
                    }
                send =
                  retrying (logResent request') waits mayPass $
                    Client.withResponse request' (httpManager http) (readCapped (httpMaxBytes http))
            now <- getMonotonicTime
            -- each hop gets what is left of the one deadline: a timeout around
            -- the whole loop would end inside this try, as a failed read
            outcome <- try (timeout (max 0 (round ((deadline - now) * 1_000_000))) send)
            case outcome of
              Left (err :: SomeException) -> pure (Left ("could not read " <> url <> ": " <> failureLine err))
              Right Nothing -> pure (Left ("could not read " <> url <> " within " <> T.pack (show (httpSeconds http)) <> " seconds"))
              Right (Just (status, responseHeaders, body, cut))
                | status `elem` [301, 302, 303, 307, 308]
                , Just location <- lookup hLocation responseHeaders ->
                    if hops == 0
                      then pure (Left ("too many redirects from " <> url))
                      else case redirectTarget request location of
                        Nothing -> pure (Left ("the redirect from " <> url <> " gives no valid address"))
                        Just next -> go deadline (hops - 1) next
                | otherwise ->
                    pure . Right $
                      Response
                        { responseStatus = status
                        , responseBody = body
                        , responseCut = cut
                        , responseUrl = url
                        , responseContentType = maybe "" TE.decodeUtf8Lenient (lookup "Content-Type" responseHeaders)
                        }
    mayPass (status, _, _, _) = statusIn downloadRetryStatuses status

-- | The request that reads an address, or 'Nothing' when it is none. The
-- client's own reader of addresses takes a word in capitals before one for
-- the request's method, so the address is parsed here.
getRequest :: Text -> Maybe Client.Request
getRequest url = readAddress url >>= Client.requestFromURI

readCapped :: Int -> Client.Response Client.BodyReader -> IO (Int, [Header], ByteString, Bool)
readCapped limit response = do
  chunks <- Client.brReadSome (Client.responseBody response) (limit + 1)
  let bytes = BL.toStrict chunks
  pure
    ( statusCode (Client.responseStatus response)
    , Client.responseHeaders response
    , BS.take limit bytes
    , BS.length bytes > limit
    )

-- | Where a redirect leads, from the request it answers and its @Location@,
-- which may be relative to the address of that request; 'Nothing' when it is
-- no address, so that the one read fails and no other.
redirectTarget :: Client.Request -> ByteString -> Maybe Text
redirectTarget request = either (const Nothing) (addressAt (Client.getUri request)) . TE.decodeUtf8'

-- | An address in its parts, once every character that no address may hold is
-- escaped; 'Nothing' when it is none.
readAddress :: Text -> Maybe URI
readAddress = parseURI . escapeURIString isAllowedInURI . T.unpack

-- | The same with the escapes of plain characters read, slashes that stand
-- together made one and then the steps up the path taken, as a server reads
-- it, to tell where an address leads.
plainAddress :: Text -> Maybe URI
plainAddress url = do
  address <- readAddress url
  let path = T.unpack (foldMap ("/" <>) (pathParts (T.pack (uriPath address))))
  parseURI (normalizePathSegments (normalizeEscape (uriToString id address{uriPath = path} "")))

-- | Where a reference leads that stands at this address, such as a link of
-- the page there; 'Nothing' when it is no address.
addressAt :: URI -> Text -> Maybe Text
addressAt base reference = do
  address <- parseURIReference (escapeURIString isAllowedInURI (T.unpack reference))
  pure (T.pack (uriToString id (address `relativeTo` base) ""))

-- | One part of an address, with every character but @A-Za-z0-9-_.~@ escaped.
escapedPart :: Text -> Text
escapedPart = TE.decodeLatin1 . urlEncode True . TE.encodeUtf8

-- | A path in an address, with each of its parts escaped and its slashes kept.
escapedPath :: Text -> Text
escapedPath = T.intercalate "/" . map escapedPart . T.splitOn "/"

-- | The addresses of a host, by a name lookup.
addressesOf :: Text -> IO [SockAddr]
addressesOf host = map addrAddress <$> getAddrInfo (Just defaultHints) (Just (T.unpack host)) Nothing

-- | Whether every address a host name resolves to is a public one.
isPublicHost :: Http -> Text -> IO Bool
isPublicHost http host = do
  resolved <- try (httpAddresses http host)
  pure $ case resolved of
    Left (_ :: SomeException) -> False
    Right [] -> False
    Right addresses -> all isPublicAddress addresses

-- | False for loopback, link-local, private, carrier-grade NAT, multicast
-- and unspecified addresses, in IPv4 and IPv6.
isPublicAddress :: SockAddr -> Bool
isPublicAddress = \case
  SockAddrInet _ address -> publicV4 (hostAddressToTuple address)
  SockAddrInet6 _ _ address _ -> publicV6 (hostAddress6ToTuple address)
  SockAddrUnix _ -> False

publicV4 :: (Word8, Word8, Word8, Word8) -> Bool
publicV4 (a, b, _, _) =
  not . or $
    [ a == 0
    , a == 10
    , a == 127
    , a == 100 && b >= 64 && b <= 127
    , a == 169 && b == 254
    , a == 172 && b >= 16 && b <= 31
    , a == 192 && b == 168
    , a >= 224
    ]

publicV6 :: (Word16, Word16, Word16, Word16, Word16, Word16, Word16, Word16) -> Bool
publicV6 (a, b, c, d, e, f, g, h)
  | (a, b, c, d, e) == (0, 0, 0, 0, 0) && f == 0xffff = publicV4 (octets g h) -- an IPv4 address mapped into IPv6
  | (a, b, c, d, e, f, g) == (0, 0, 0, 0, 0, 0, 0) = False -- unspecified and loopback
  | a .&. 0xfe00 == 0xfc00 = False -- unique local
  | a .&. 0xffc0 == 0xfe80 = False -- link-local
  | a .&. 0xff00 == 0xff00 = False -- multicast
  | otherwise = True
  where
    octets g' h' =
      let w = (fromIntegral g' * 65536 + fromIntegral h') :: Word32
          byte n = fromIntegral ((w `shiftR` n) .&. 0xff) :: Word8
       in (byte 24, byte 16, byte 8, byte 0)
