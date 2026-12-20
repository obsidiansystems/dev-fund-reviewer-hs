-- | What the decision tools tell the model about the claims it may record,
-- and how they give it what code read.
module Dfreview.Agent.Tools.DecideSpec (spec) where

import Data.Aeson (eitherDecodeStrict')
import Data.List (sort)
import Data.Text.Encoding (encodeUtf8)
import Dfreview.Agent.Tools.Decide (claimForms, modelSummary)
import Dfreview.Types.Claim (ClaimInput (..), Standing (..), Trust (..), VerifiedClaim (..), claimType)
import Test.Hspec

spec :: Spec
spec = do
  describe "claimForms" $ do
    it "shows the model, for every kind of claim, a form that code reads as that claim" $
      fmap (sort . map claimType) (traverse claimOf claimForms)
        `shouldBe` Right
          [ "CODE_CHECK"
          , "FILE_AT_REF"
          , "NAME_AT_REF"
          , "NOT_VERIFIABLE"
          , "PACKAGE_AT_DATE"
          , "RELEASE_AT_DATE"
          , "REPORT_TEXT"
          , "RUN_LINES"
          , "RUN_RESULT"
          , "SCAN_FACT"
          , "SPEC_TEXT"
          , "TEXT_AT_REF"
          , "URL_TEXT"
          ]

  describe "modelSummary" $
    it "gives a code check's words in a data block of the team's, since they name what the check looked at" $
      modelSummary checked
        `shouldBe` "<data origin=\"team\">\nMS-EVIDENCE passed (https://acme.example/blog/shipped): link opens\n</data>"
  where
    claimOf (_, form) = eitherDecodeStrict' (encodeUtf8 form) :: Either String ClaimInput

-- | A claim on the code check of a page the report links.
checked :: VerifiedClaim
checked =
  VerifiedClaim
    { claimId = "c0ffee"
    , claimInput = CodeCheck "1e4bb1"
    , claimTrust = Independent
    , claimStanding = Observed
    , claimSummary = "MS-EVIDENCE passed (https://acme.example/blog/shipped): link opens"
    , claimQuote = Nothing
    , claimSources = ["https://acme.example/blog/shipped"]
    }
