-- | What a session reads of the logs its proxy writes on the session's
-- disk: whether Squid started with the check of TLS names, the hosts it
-- refused, and how much the runs downloaded. A proxy that was taken over
-- can put anything in that folder, so a log is read only when it is a plain
-- file, without following a link or waiting on a pipe, and at most
-- 'logCapBytes' of it at a time.
module Dfreview.Sandbox.Proxy.Logs
  ( waitForTlsCheck
  , accessLogLines
  , AccessLine (..)
  , accessLine
  , refusedHosts
  , accessLogSize
  , sentBytes
  , downloadedBytes
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, finally, try)
import Control.Monad (unless)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, getCurrentTime)
import Dfreview.Sandbox.Docker (logCapBytes)
import System.FilePath ((</>))
import System.IO (SeekMode (AbsoluteSeek), hClose, hSeek)
import System.Posix.Files (fileSize, getFdStatus, getSymbolicLinkStatus, isRegularFile)
import System.Posix.IO (OpenFileFlags (nofollow, nonBlock), OpenMode (ReadOnly), closeFd, defaultFileFlags, fdToHandle, openFd)
import Text.Read (readMaybe)

-- | Wait until Squid's cache log shows that Squid accepts connections with
-- ssl-bump. Without that, a tunnel to an approved host could carry any TLS
-- name. The wait has no end of its own: 'Dfreview.Sandbox.Proxy.withProxy'
-- stops it when the proxy's container ends, or at its time limit.
waitForTlsCheck :: FilePath -> IO ()
waitForTlsCheck dir = do
  started <- BS.isInfixOf "Accepting SSL bumped " <$> proxyFileFrom 0 (dir </> "cache.log")
  unless started (threadDelay 200_000 >> waitForTlsCheck dir)

-- | Squid's access log, in the folder where the proxy writes its logs.
accessLogFile :: FilePath -> FilePath
accessLogFile dir = dir </> "access.log"

-- | The proxy's access log as it reads now, one request per line, from the
-- folder where the proxy writes it: at most 'logCapBytes' of it, from the
-- given byte on. Empty when it cannot be read.
accessLogLines :: FilePath -> Integer -> IO [Text]
accessLogLines dir from = filter (not . T.null) . T.lines . TE.decodeUtf8Lenient <$> proxyFileFrom from (accessLogFile dir)

-- | At most 'logCapBytes' of a file the proxy wrote, from the given byte
-- on, or nothing when it is not a plain file.
proxyFileFrom :: Integer -> FilePath -> IO BS.ByteString
proxyFileFrom from path = either (\(_ :: IOException) -> BS.empty) id <$> try readPlain
  where
    readPlain = do
      fd <- openFd path ReadOnly defaultFileFlags{nofollow = True, nonBlock = True}
      plain <- isRegularFile <$> getFdStatus fd
      if plain
        then do
          handle <- fdToHandle fd
          (hSeek handle AbsoluteSeek from >> BS.hGet handle logCapBytes) `finally` hClose handle
        else closeFd fd >> pure BS.empty

-- | What a session reads of one line of the proxy's access log.
data AccessLine = AccessLine
  { accessTarget :: Text
  -- ^ What a run asked for: @host:port@ in a CONNECT, else a whole URL.
  , accessHttpStatus :: Text
  , accessSquidStatus :: Text
  -- ^ What Squid did with the request, such as @TCP_DENIED@.
  , accessSent :: Maybe Integer
  -- ^ The bytes the proxy sent to the run.
  , accessTlsStep :: Maybe Text
  -- ^ What Squid did with a tunnel, such as @splice@ or @terminate@.
  , accessTlsName :: Maybe Text
  -- ^ The TLS name the run gave, URL-quoted.
  }
  deriving stock (Eq, Show)

-- | Read a line in the @dfr@ format of @sandbox/egress/squid.conf@, where a
-- @-@ stands for no value. A line with more or fewer than twelve words gives
-- nothing.
accessLine :: Text -> Maybe AccessLine
accessLine line = case T.words line of
  [_time, _client, _method, target, httpStatus, squidStatus, sent, _received, _milliseconds, _server, tlsStep, tlsName] ->
    Just
      AccessLine
        { accessTarget = target
        , accessHttpStatus = httpStatus
        , accessSquidStatus = squidStatus
        , accessSent = readMaybe (T.unpack sent)
        , accessTlsStep = given tlsStep
        , accessTlsName = given tlsName
        }
  _ -> Nothing
  where
    given word = if word == "-" then Nothing else Just word

-- | The hosts that lines of the access log show refused, each once: a
-- request Squid denied, or a tunnel it closed because the client's TLS
-- name was not approved.
refusedHosts :: [Text] -> [Text]
refusedHosts = Set.toList . Set.fromList . mapMaybe (\line -> accessLine line >>= refused)
  where
    refused line
      | "DENIED" `T.isInfixOf` accessSquidStatus line || accessHttpStatus line == "403" =
          Just (hostOf (accessTarget line))
      | accessTlsStep line == Just "terminate" = T.toLower <$> accessTlsName line
      | otherwise = Nothing
    -- a CONNECT names host:port, any other request a whole URL, and an IPv6
    -- address stands in brackets; a plain request keeps its http://, since the
    -- proxy refuses it for an approved host too
    hostOf target = scheme <> T.toLower (hostIn (afterScheme target))
      where
        scheme = if "http://" `T.isPrefixOf` target then "http://" else ""
    hostIn authority = case T.stripPrefix "[" authority of
      Just address -> T.takeWhile (/= ']') address
      Nothing -> T.takeWhile (\c -> c /= ':' && c /= '/') authority
    afterScheme target = case T.breakOn "://" target of
      (_, rest) | not (T.null rest) -> T.drop 3 rest
      _ -> target

-- | How many bytes the proxy's access log holds now, in the folder where
-- the proxy writes it, or 0 when there is no plain file of that name.
accessLogSize :: FilePath -> IO Integer
accessLogSize dir = either (\(_ :: IOException) -> 0) sizeOf <$> try (getSymbolicLinkStatus (accessLogFile dir))
  where
    sizeOf status = if isRegularFile status then toInteger (fileSize status) else 0

-- | The bytes that the proxy sent to the runs, by these lines of its access
-- log. A line without a count adds nothing.
sentBytes :: [Text] -> Integer
sentBytes = sum . mapMaybe (\line -> accessLine line >>= accessSent)

-- | 'sentBytes' of the proxy's whole access log as it reads now, from the
-- folder where the proxy writes it, however long the log is, or 0 when it
-- cannot be read: a review does not stop for a count that is not there. Each
-- call reads it from its start, since a usual log is small and a session
-- then keeps no count of its own. No more of it is read after the given time,
-- since a proxy that was taken over could write one without end.
downloadedBytes :: FilePath -> UTCTime -> IO Integer
downloadedBytes dir end = go 0 0
  where
    go from !sent = do
      now <- getCurrentTime
      part <- if now >= end then pure BS.empty else wholeLinesFrom from
      if BS.null part
        then pure sent
        else go (from + toInteger (BS.length part)) (sent + sentBytes (T.lines (TE.decodeUtf8Lenient part)))
    -- the next part starts after the last line feed of this one
    wholeLinesFrom from = BC.dropWhileEnd (/= '\n') <$> proxyFileFrom from (accessLogFile dir)
