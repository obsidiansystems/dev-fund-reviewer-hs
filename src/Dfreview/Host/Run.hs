-- | One plan's run on the test host: its body and artifacts into the
-- folder its jobs read, @sandboxJob@ with the host's signing key, and the
-- logs that result names kept in the folder the service serves them from.
module Dfreview.Host.Run
  ( planFolder
  , writePlan
  , runPlan
  , keepLogs
  ) where

import Control.Monad (forM_)
import Data.Aeson (eitherDecodeStrict')
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Dfreview.Artifact qualified as Artifact
import Dfreview.Host.Config (HostConfig (..))
import Dfreview.Host.Plan (ArtifactText (..), PlanBody (..), parseBody)
import Dfreview.Host.Queue (PlanRecord (..))
import Dfreview.Host.Queue.Store (orSay, say)
import Dfreview.Job.Env (newEnv)
import Dfreview.Job.Sandbox (sandboxJob)
import Dfreview.Types.Sandbox (LogFile (..), RunRecord (recordLog), SandboxResult (..), Signed (..))
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))

-- | The folder one plan keeps its body, run folder and logs in.
planFolder :: HostConfig -> Text -> FilePath
planFolder config planId = configData config </> "plans" </> T.unpack planId

-- | The plan's body and artifacts into its folder, before the worker may
-- take it.
writePlan :: HostConfig -> PlanRecord -> ByteString -> PlanBody -> IO ()
writePlan config record bytes planBody = do
  let folder = planFolder config (planRecordId record)
  createDirectoryIfMissing True (folder </> "run")
  BS.writeFile (folder </> "body") bytes
  writeArtifacts folder planBody

-- | The plan's three artifacts into its run folder, each as its job wrote
-- it, with the digest the job gave as the digest the next job reads it by.
writeArtifacts :: FilePath -> PlanBody -> IO ()
writeArtifacts folder planBody = do
  let run = folder </> "run"
      write name artifact = do
        BS.writeFile (run </> name) (TE.encodeUtf8 (artifactText artifact))
        TIO.writeFile (run </> name <> ".sha256") (artifactSha256 artifact <> "\n")
  write "start.json" (bodyStart planBody)
  write "checks.json" (bodyChecks planBody)
  write "queued.json" (bodyQueued planBody)

-- | One plan's run: the body as it arrived, the artifacts it names, and
-- @sandboxJob@, which writes @sandbox.json@ signed with the host's key.
runPlan :: HostConfig -> PlanRecord -> IO ()
runPlan config record = do
  let folder = planFolder config (planRecordId record)
      runFolder = folder </> "run"
  bytes <- BS.readFile (folder </> "body")
  body <- either (fail . T.unpack) pure (parseBody bytes)
  createDirectoryIfMissing True runFolder
  env <- newEnv runFolder (digestsOf body)
  signed <- sandboxJob env (Just (configKey config))
  keepLogs folder signed

-- | The digests the plan's artifacts came with, which the jobs read them by.
digestsOf :: PlanBody -> Artifact.Digests
digestsOf body =
  Map.fromList
    [ (Artifact.Start, artifactSha256 (bodyStart body))
    , (Artifact.Checks, artifactSha256 (bodyChecks body))
    , (Artifact.Queued, artifactSha256 (bodyQueued body))
    ]

-- | Copy the files the signed result names from the session's log folder
-- to the plan's @logs@, where the log route reads them. One that cannot be
-- copied is left out, since the signed result stands without it.
keepLogs :: FilePath -> Signed -> IO ()
keepLogs folder signed =
  case eitherDecodeStrict' (TE.encodeUtf8 (signedPayload signed)) of
    Left _ -> pure ()
    Right result ->
      forM_ (mapMaybe recordLog (resultRuns result)) $ \logFile -> do
        let name = T.unpack (logName logFile)
            sources =
              [ folder </> "run" </> "sandbox" </> "logs" </> name
              , folder </> "run" </> "logs" </> name
              ]
            target = folder </> "logs" </> name
            what = "the log " <> logName logFile <> " could not be kept"
        source <- firstExisting sources
        case source of
          Nothing -> say (what <> ": it is not in the session's log folder")
          Just path -> orSay what $ do
            createDirectoryIfMissing True (folder </> "logs")
            copyFile path target

-- | The first of these files that is there.
firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting paths = case paths of
  [] -> pure Nothing
  (path : rest) -> do
    there <- doesFileExist path
    if there then pure (Just path) else firstExisting rest
