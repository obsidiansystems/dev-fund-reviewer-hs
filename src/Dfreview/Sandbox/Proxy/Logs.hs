-- | What a session reads of the logs its proxy writes on the session's
-- disk: whether Squid started with the check of TLS names, and the hosts
-- it refused. A proxy that was taken over can put anything in that folder,
-- so a log is read only when it is a plain file, without following a link
-- or waiting on a pipe, and only up to 'logCapBytes'.
module Dfreview.Sandbox.Proxy.Logs
  ( waitForTlsCheck
  , accessLogLines
  , refusedHosts
  , accessLogSize
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, finally, try)
import Control.Monad (unless)
import Data.ByteString qualified as BS
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Sandbox.Docker (logCapBytes)
import System.FilePath ((</>))
import System.IO (SeekMode (AbsoluteSeek), hClose, hSeek)
import System.Posix.Files (fileSize, getFdStatus, getSymbolicLinkStatus, isRegularFile)
import System.Posix.IO (OpenFileFlags (nofollow, nonBlock), OpenMode (ReadOnly), closeFd, defaultFileFlags, fdToHandle, openFd)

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

-- | The hosts that lines of the access log show refused, each once: a
-- request Squid denied, or a tunnel it closed because the client's TLS
-- name was not approved. A line is in the @dfr@ format of
-- @sandbox/egress/squid.conf@: time, client, method, host:port, HTTP
-- status, Squid status, two byte counts, milliseconds, server, TLS step
-- and TLS name.
refusedHosts :: [Text] -> [Text]
refusedHosts = Set.toList . Set.fromList . concatMap refused
  where
    refused line = case T.words line of
      (_ : _ : _ : target : httpStatus : squidStatus : rest)
        | "DENIED" `T.isInfixOf` squidStatus || httpStatus == "403" -> [hostOf target]
        | (_ : _ : _ : _ : step : name : _) <- rest, step == "terminate", name /= "-" -> [T.toLower name]
      _ -> []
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
