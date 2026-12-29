-- | Open the location a claim names and say what is there. The model
-- supplies only the location; each kind of claim is checked against its own
-- source, and what code read there is the fact.
module Dfreview.Verify.Claims (verifyClaim, onlySearchesMade) where

import Data.Text (Text)
import Dfreview.Types.Claim (ClaimInput (..), PackageVersion (..), VerifiedClaim)
import Dfreview.Verify.Claims.Facts (verifyPackage, verifyRelease, verifyScanFact)
import Dfreview.Verify.Claims.Repo (verifyFile, verifyName, verifyText)
import Dfreview.Verify.Claims.Runs (verifyCodeCheck, verifyRunLines, verifyRunResult)
import Dfreview.Verify.Claims.Texts (onlySearchesMade, verifyCommentText, verifyNotVerifiable, verifyReportText, verifySpecText, verifyUrlText)
import Dfreview.Verify.Sources (Facts, Sources)

-- | Open the location a claim names and say what is there, or why the claim
-- is refused. Each checker gets the claim's fields, and the claim itself
-- to record in its answer.
verifyClaim :: Sources -> Facts -> ClaimInput -> IO (Either Text VerifiedClaim)
verifyClaim sources facts input = case input of
  TextAtRef repo path from to -> verifyText sources facts input repo path from to
  FileAtRef repo path present -> verifyFile sources facts input repo path present
  NameAtRef repo name present -> verifyName sources facts input repo name present
  PackageAtDate ecosystem name version present -> verifyPackage sources facts input (PackageVersion ecosystem name version) present
  ReleaseAtDate repo tag present -> verifyRelease sources facts input repo tag present
  RunResult runId -> verifyRunResult sources facts input runId
  RunLines runId from to -> verifyRunLines sources facts input runId from to
  UrlText url quote -> verifyUrlText sources facts input url quote
  DeliveredPage url quote -> verifyUrlText sources facts input url quote
  ReportText commentId from to -> verifyReportText sources facts input commentId from to
  CommentText commentId from to -> verifyCommentText sources facts input commentId from to
  SpecText doc from to -> verifySpecText sources facts input doc from to
  ScanFact path pointer -> verifyScanFact sources facts input path pointer
  CodeCheck finding -> verifyCodeCheck sources facts input finding
  NotVerifiable reason searched -> verifyNotVerifiable sources facts input reason searched
