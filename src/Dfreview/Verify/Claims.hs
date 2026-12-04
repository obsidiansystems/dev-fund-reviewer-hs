-- | Open the location a claim names and say what is there. The model
-- supplies only the location; each kind of claim is checked against its own
-- source, and what code read there is the fact.
module Dfreview.Verify.Claims (verifyClaim) where

import Data.Text (Text)
import Dfreview.Types.Claim (ClaimInput (..), VerifiedClaim)
import Dfreview.Verify.Claims.Facts (verifyPackage, verifyRelease, verifyScanFact)
import Dfreview.Verify.Claims.Repo (verifyFile, verifyName, verifyText)
import Dfreview.Verify.Claims.Runs (verifyCodeCheck, verifyRunLines, verifyRunResult)
import Dfreview.Verify.Claims.Texts (verifyNotVerifiable, verifyReportText, verifySpecText, verifyUrlText)
import Dfreview.Verify.Sources (Facts, Sources)

-- | Open the location a claim names and say what is there, or why the claim
-- is refused.
verifyClaim :: Sources -> Facts -> ClaimInput -> IO (Either Text VerifiedClaim)
verifyClaim sources facts input = case input of
  TextAtRef {} -> verifyText sources facts input
  FileAtRef {} -> verifyFile sources facts input
  NameAtRef {} -> verifyName sources facts input
  PackageAtDate {} -> verifyPackage sources facts input
  ReleaseAtDate {} -> verifyRelease sources facts input
  RunResult {} -> verifyRunResult sources facts input
  RunLines {} -> verifyRunLines sources facts input
  UrlText {} -> verifyUrlText sources facts input
  ReportText {} -> verifyReportText sources facts input
  SpecText {} -> verifySpecText sources facts input
  ScanFact {} -> verifyScanFact sources facts input
  CodeCheck {} -> verifyCodeCheck sources facts input
  NotVerifiable {} -> verifyNotVerifiable sources facts input
