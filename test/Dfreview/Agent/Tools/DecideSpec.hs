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

  describe "modelSummary" $ do
    it "gives a code check's words in a data block of the team's, since they name what the check looked at" $
      modelSummary checked
        `shouldBe` "<data origin=\"team\">\nMS-EVIDENCE passed (https://acme.example/blog/shipped): link opens\n</data>"

    it "gives the words of a claim that a name is present in a data block of the code's, since they give the path of a delivered file" $
      modelSummary checked{claimInput = NameAtRef "acme/widget" "Widget" True, claimSummary = "Widget occurs at src/main.rs:2 in acme/widget@0123456789ab"}
        `shouldBe` "<data origin=\"code\">\nWidget occurs at src/main.rs:2 in acme/widget@0123456789ab\n</data>"

    it "gives the words of a claim that a name is absent as they are, since they are the bot's own" $
      modelSummary checked{claimInput = NameAtRef "acme/widget" "Gadget" False, claimSummary = "the bot's search finds no Gadget in the text files at acme/widget@0123456789ab"}
        `shouldBe` "the bot's search finds no Gadget in the text files at acme/widget@0123456789ab"

    it "gives the words of a claim on a Scan answer in a data block of Scan's, since they give the value found there" $
      modelSummary checked{claimInput = ScanFact "/v0/dso" "/dso_party_id", claimSummary = "Scan GET /v0/dso: /dso_party_id is DSO::1220"}
        `shouldBe` "<data origin=\"scan\">\nScan GET /v0/dso: /dso_party_id is DSO::1220\n</data>"

    it "gives the words of a claim on a run as they are, since they hold no text from outside" $
      modelSummary checked{claimInput = RunResult "a2", claimSummary = "run a2 failed (cargo test), with no network, exit 1, 1 passed, 3 failed"}
        `shouldBe` "run a2 failed (cargo test), with no network, exit 1, 1 passed, 3 failed"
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
