-- | The files of a run folder, read and written by digest.
--
-- The jobs of one review hand JSON files to each other. Any job could
-- replace another job's file, but a job can set only its own outputs. So
-- each job publishes the sha256 of the file it wrote as a job output, and
-- a later job reads a file only when its bytes have the digest it was
-- given.
module Dfreview.Artifact
  ( Name (..)
  , fileName
  , baseName
  , Digests
  , digestsFromEnv
  , writeArtifact
  , readArtifact
  , readOptional
  , writeOutput
  , outputLine
  , inGitHubActions
  ) where

import Control.Monad (when)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict')
import Data.ByteString qualified as BS
import Data.Char (toUpper)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Json (encodePretty, sha256Hex)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>))

-- | The artifacts of a review, in the order the jobs write them.
data Name = Start | Board | Checks | Evidence | Investigate | Queued | Sandbox | Assess | Final | Verdicts | Publish | Manifest
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | @start.json@, @checks.json@, ...
fileName :: Name -> FilePath
fileName name = baseName name <> ".json"

-- | The artifact's name without @.json@: @start@, @checks@, ...
baseName :: Name -> String
baseName = \case
  Start -> "start"
  Board -> "board"
  Checks -> "checks"
  Evidence -> "evidence"
  Investigate -> "investigate"
  Queued -> "queued"
  Sandbox -> "sandbox"
  Assess -> "assess"
  Final -> "final"
  Verdicts -> "verdicts"
  Publish -> "publish"
  Manifest -> "manifest"

-- | The digests a job was given for the files it reads.
type Digests = Map Name Text

-- | The digests in @DFREVIEW_DIGEST_START@, @DFREVIEW_DIGEST_CHECKS@, ...,
-- which the workflow sets from the outputs of the jobs before.
digestsFromEnv :: IO Digests
digestsFromEnv = do
  found <- mapM lookupDigest [minBound .. maxBound]
  pure (Map.fromList [(name, T.pack digest) | Just (name, digest) <- found, not (null digest)])
  where
    lookupDigest name =
      fmap (name,) <$> lookupEnv ("DFREVIEW_DIGEST_" <> map toUpper (baseName name))

-- | Whether this program is running in a GitHub Actions job.
inGitHubActions :: IO Bool
inGitHubActions = (== Just "true") <$> lookupEnv "GITHUB_ACTIONS"

-- | Write an artifact, the @.sha256@ file beside it and, in GitHub
-- Actions, the job output @<name>_sha256@. Returns the digest.
writeArtifact :: ToJSON a => FilePath -> Name -> a -> IO Text
writeArtifact dir name value = do
  createDirectoryIfMissing True dir
  let bytes = encodePretty value
      digest = sha256Hex bytes
  BS.writeFile (dir </> fileName name) bytes
  TIO.writeFile (dir </> fileName name <> ".sha256") (digest <> "\n")
  writeOutput (T.pack (baseName name) <> "_sha256") digest
  pure digest

-- | Read an artifact whose bytes have the digest given for it.
--
-- In GitHub Actions a digest must be given: the @.sha256@ file travels
-- with the artifact, so there it proves nothing. Outside Actions that file
-- is used when no digest is given.
readArtifact :: FromJSON a => Digests -> FilePath -> Name -> IO a
readArtifact digests dir name = do
  let path = dir </> fileName name
  actions <- inGitHubActions
  expected <- case Map.lookup name digests of
    Just digest -> pure digest
    Nothing
      | actions -> fail ("no digest was given for " <> path)
      | otherwise -> T.strip <$> TIO.readFile (path <> ".sha256")
  bytes <- BS.readFile path
  when (sha256Hex bytes /= expected) $
    fail (path <> " does not have the digest its job gave: it was changed after it was written")
  either (\err -> fail (path <> ": " <> err)) pure (eitherDecodeStrict' bytes)

-- | Read an artifact a job may do without: 'Nothing' when the file is not
-- there and no digest was given for it.
readOptional :: FromJSON a => Digests -> FilePath -> Name -> IO (Maybe a)
readOptional digests dir name = do
  present <- doesFileExist (dir </> fileName name)
  if present || Map.member name digests
    then Just <$> readArtifact digests dir name
    else pure Nothing

-- | Set a job output, when GitHub Actions gives a file for them. A value
-- with a line break stops the job.
writeOutput :: Text -> Text -> IO ()
writeOutput key value = do
  target <- lookupEnv "GITHUB_OUTPUT"
  case target of
    Nothing -> pure ()
    Just path -> either (fail . T.unpack) (TIO.appendFile path) (outputLine key value)

-- | The line that sets one job output, or why the value cannot be one:
-- GitHub reads a value written this way only to the end of its line.
outputLine :: Text -> Text -> Either Text Text
outputLine key value
  | T.any (\c -> c == '\r' || c == '\n') value = Left ("the job output " <> key <> " holds a line break")
  | otherwise = Right (key <> "=" <> value <> "\n")
