-- | What a session reads of the logs its proxy writes on the session's
-- disk: whether Squid started with the check of TLS names, and the hosts
-- it refused. A proxy that was taken over can put anything in that folder,
-- so a log is read only when it is a plain file, without following a link
-- or waiting on a pipe, and only up to 'logCapBytes'.
module Dfreview.Sandbox.Proxy.Logs
  ( cacheLogAtStart
  , tlsRefusal
  , accessLogLines
  , refusedHosts
  , accessLogSize
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, finally, try)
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

-- | Squid's cache log once it shows that Squid opened its port or stopped
-- on an error, or as it reads 30 seconds after the proxy was started.
cacheLogAtStart :: FilePath -> IO Text
cacheLogAtStart dir = go (150 :: Int)
  where
    go tries = do
      -- whole lines only: Squid may be writing the last one
      logged <- T.dropWhileEnd (/= '\n') . TE.decodeUtf8Lenient <$> proxyFileFrom 0 (dir </> "cache.log")
      if tries <= 1 || any (`T.isInfixOf` logged) ["Accepting ", "FATAL"]
        then pure logged
        else threadDelay 200_000 >> go (tries - 1)

-- | Why the session's proxy may not be used, from Squid's cache log, or
-- 'Nothing' when Squid accepts connections with ssl-bump. Squid opens its
-- port without ssl-bump when its certificate does not load, and a tunnel
-- to an approved name could then carry any TLS name. The reason quotes
-- the line that shows why.
tlsRefusal :: Text -> Maybe Text
tlsRefusal cacheLog
  | "Accepting SSL bumped " `T.isInfixOf` cacheLog = Nothing
  | "Accepting " `T.isInfixOf` cacheLog = Just ("the proxy cannot check TLS names: " <> shown ["Will not bump", "Disabling ssl-bump", "Accepting "])
  | otherwise = Just ("the proxy did not start: " <> shown ["FATAL"])
  where
    shown telling = case [T.take 200 found | row <- T.lines cacheLog, phrase <- telling, let found = snd (T.breakOn phrase row), not (T.null found)] of
      first : _ -> first
      [] -> "Squid did not say why"

-- | The proxy's access log as it reads now, one request per line, from the
-- folder where the proxy writes it: at most 'logCapBytes' of it, from the
-- given byte on. Empty when it cannot be read.
accessLogLines :: FilePath -> Integer -> IO [Text]
accessLogLines dir from = filter (not . T.null) . T.lines . TE.decodeUtf8Lenient <$> proxyFileFrom from (dir </> "access.log")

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
    -- address stands in brackets
    hostOf target = T.toLower (hostIn (afterScheme target))
    hostIn authority = case T.stripPrefix "[" authority of
      Just address -> T.takeWhile (/= ']') address
      Nothing -> T.takeWhile (`notElem` [':', '/']) authority
    afterScheme target = case T.breakOn "://" target of
      (_, rest) | not (T.null rest) -> T.drop 3 rest
      _ -> target

-- | How many bytes the proxy's access log holds now, in the folder where
-- the proxy writes it, or 0 when there is no plain file of that name.
accessLogSize :: FilePath -> IO Integer
accessLogSize dir = either (\(_ :: IOException) -> 0) sizeOf <$> try (getSymbolicLinkStatus (dir </> "access.log"))
  where
    sizeOf status = if isRegularFile status then toInteger (fileSize status) else 0
