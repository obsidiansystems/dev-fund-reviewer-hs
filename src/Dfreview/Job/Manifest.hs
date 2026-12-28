-- | The @manifest@ job: the record of a run, written whatever happened in
-- it, from whatever artifacts the run folder holds. The monthly totals of
-- runs, builds and model spend are counted from these records.
module Dfreview.Job.Manifest
  ( manifestJob
  , ManifestFacts (..)
  , manifestOutcomeOf
  , modelUsed
  , wroteReview
  , digestOfFiles
  , folderDigests
  , folderDigestOf
  ) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import Data.Aeson (eitherDecodeStrict')
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (fromRight)
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (getCurrentTime)
import Dfreview.Artifact qualified as Artifact
import Dfreview.Config (Root (..), rootFile)
import Dfreview.Job.Env (Env (..), readInput, readOptionalInput, writeResult)
import Dfreview.Json (sha256Hex)
import Dfreview.Types.Artifacts
  ( AssessArtifact (..)
  , EvidenceArtifact (..)
  , InvestigateArtifact (..)
  , Manifest (..)
  , Spend (..)
  , StaticAnalysisArtifact (..)
  , noSpend
  )
import Dfreview.Types.Run (Mode (..), RunInfo (..))
import Dfreview.Types.Sandbox (SandboxResult (..), Signed (..))
import Dfreview.Types.Verdict (Assessment (..))
import Dfreview.Types.Writes (FinalArtifact (..), PublishRecord (..), StartArtifact (..), reviewWrite, writeLine)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))

-- | The record of a run: how it ended, what it built, what the model
-- spent, and the digests of every artifact and instruction folder it
-- used.
manifestJob :: Env -> IO Manifest
manifestJob env = do
  start <- readInput env Artifact.Start
  checks <- readOptionalInput env Artifact.Checks
  evidence <- readOptionalInput env Artifact.Evidence
  investigate <- readOptionalInput env Artifact.Investigate
  assess <- readOptionalInput env Artifact.Assess
  sandbox <- readOptionalInput env Artifact.Sandbox
  final <- readOptionalInput env Artifact.Final
  publish <- readOptionalInput env Artifact.Publish
  now <- getCurrentTime
  artifacts <- artifactHashes (envDir env)
  instructions <- folderDigests (envRoot env) instructionFolders
  let facts =
        ManifestFacts
          { factsStarted = startGo start
          , factsMeasured = runMode (startRun start) == Measure
          , factsUnchanged = maybe False checksUnchanged checks
          , factsEvidenceStopped = maybe False evidenceStop evidence
          , factsReviewed = maybe False finalPost final && maybe False (isJust . assessAssessment) assess
          , factsPosted = wroteReview publish
          }
      record =
        Manifest
          { manifestIssue = startIssue start
          , manifestRun = startRun start
          , manifestBot = startBot start
          , manifestFinishedAt = now
          , manifestOutcome = manifestOutcomeOf facts
          , manifestModel = modelUsed evidence assess
          , manifestSpend = latestSpend evidence investigate assess
          , manifestBuilds = buildsOf sandbox
          , manifestArtifacts = artifacts
          , manifestInstructions = instructions
          }
  _ <- writeResult env Artifact.Manifest record
  pure record

-- | The instruction folders whose content a manifest records.
instructionFolders :: [FilePath]
instructionFolders = ["prompts", "knowledge", "criteria", "config"]

-- | The facts the outcome is decided from: whether the start went on, the
-- mode, and which later artifacts the run left.
data ManifestFacts = ManifestFacts
  { factsStarted :: Bool
  -- ^ The start let the run go on.
  , factsMeasured :: Bool
  -- ^ The run is a measurement, which posts nothing.
  , factsUnchanged :: Bool
  -- ^ The daily pass found the report as the posted review read it.
  , factsEvidenceStopped :: Bool
  -- ^ The evidence check stopped the run before the criteria.
  , factsReviewed :: Bool
  -- ^ An assessment was made, and @final.json@ asks to post its comment.
  , factsPosted :: Bool
  -- ^ The writer's @publish.json@ says that the review's comment was written.
  }

-- | Whether the writer wrote the review's comment: its record lists a write
-- whose line starts with 'reviewWrite' and a colon. The line is there also
-- when a later write, a cc comment, a reaction or the Status, failed. The
-- text for a run that could not finish has a line of its own, which starts
-- with @the bot comment, saying@. A dry run lists the writes it would make
-- and makes none, and without the writer's record nothing says that it wrote.
wroteReview :: Maybe PublishRecord -> Bool
wroteReview = maybe False (\record -> not (publishDryRun record) && any (writeLine reviewWrite "" `T.isPrefixOf`) (publishWrites record))

-- | How a run ended, in words: the one word of the monthly counts.
manifestOutcomeOf :: ManifestFacts -> Text
manifestOutcomeOf facts
  | not (factsStarted facts) = "not-started"
  | factsMeasured facts = "measurement"
  | factsUnchanged facts = "unchanged"
  | factsEvidenceStopped facts = "evidence-incomplete"
  | factsReviewed facts && factsPosted facts = "review-posted"
  | otherwise = "could-not-finish"

-- | The spend the latest model job wrote: assess, else investigate, else
-- evidence, else nothing. Every job starts from the spend before it, so
-- the latest is the whole of it.
latestSpend :: Maybe EvidenceArtifact -> Maybe InvestigateArtifact -> Maybe AssessArtifact -> Spend
latestSpend evidence investigate assess = case assess of
  Just artifact -> assessSpend artifact
  Nothing -> case investigate of
    Just artifact -> investigateSpend artifact
    Nothing -> maybe noSpend evidenceSpend evidence

-- | The model that judged the criteria, else the one that was asked for the
-- evidence, also when it did not answer.
modelUsed :: Maybe EvidenceArtifact -> Maybe AssessArtifact -> Maybe Text
modelUsed evidence assess = (assessmentModel <$> (assess >>= assessAssessment)) <|> (evidence >>= evidenceModel)

-- | The runs of the test host's result. The payload is decoded but its
-- signature is not checked here: the job only counts what ran.
buildsOf :: Maybe Signed -> Int
buildsOf signed = case signed of
  Nothing -> 0
  Just payload -> case eitherDecodeStrict' (TE.encodeUtf8 (signedPayload payload)) of
    Right result -> length (resultRuns result)
    Left _ -> 0

-- | The sha256 of each file in the run folder, by file name.
artifactHashes :: FilePath -> IO (Map Text Text)
artifactHashes dir = do
  names <- listDir dir
  hashes <- mapM hashOne names
  pure (Map.fromList (concat hashes))
  where
    hashOne name = do
      let path = dir </> name
      directory <- doesDirectoryExist path
      if directory
        then pure []
        else do
          bytes <- readFileBytes path
          pure [(T.pack name, sha256Hex bytes)]

-- | The sha256 of each instruction folder that the checkout has, by the
-- folder's name: prompts, knowledge, criteria and config. A folder that
-- is not there has no entry.
folderDigests :: Root -> [FilePath] -> IO (Map Text Text)
folderDigests root folders = do
  digests <- mapM one folders
  pure (Map.fromList [(T.pack folder, digest) | (folder, Just digest) <- zip folders digests])
  where
    one folder = do
      let path = rootFile root folder
      there <- doesDirectoryExist path
      if there then Just <$> folderDigestOf path else pure Nothing

-- | The sha256 of a folder: of each file's @path\0sha256@ line, in path
-- order. The same files give the same digest, so a review can be matched
-- to the instructions that made it.
folderDigestOf :: FilePath -> IO Text
folderDigestOf folder = digestOfFiles <$> walk "" folder

-- | The digest of a folder's files, as (path relative to the folder,
-- bytes). Order does not matter; a rename does.
digestOfFiles :: [(FilePath, ByteString)] -> Text
digestOfFiles files = sha256Hex (TE.encodeUtf8 (T.concat (map line (sortOn fst files))))
  where
    line (path, bytes) = T.pack path <> "\0" <> sha256Hex bytes <> "\n"

-- | Every file under a folder, with its path relative to the folder and
-- separated by @/@.
walk :: FilePath -> FilePath -> IO [(FilePath, ByteString)]
walk prefix folder = do
  names <- listDir folder
  concat <$> mapM (one prefix folder) names
  where
    one prefix' dir name = do
      let path = dir </> name
          relative = if null prefix' then name else prefix' <> "/" <> name
      directory <- doesDirectoryExist path
      if directory
        then walk relative path
        else do
          bytes <- readFileBytes path
          pure [(relative, bytes)]

-- | The names of a folder, sorted.
listDir :: FilePath -> IO [FilePath]
listDir folder = do
  outcome <- try (listDirectory folder) :: IO (Either IOException [FilePath])
  pure (either (const []) sort outcome)

readFileBytes :: FilePath -> IO ByteString
readFileBytes path = do
  outcome <- try (BS.readFile path) :: IO (Either IOException ByteString)
  pure (fromRight BS.empty outcome)
