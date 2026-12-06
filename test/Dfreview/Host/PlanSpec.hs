-- | 'Dfreview.Host.Plan.parseBody': a plan's fields and each artifact's
-- text against the digest its job gave, on small bodies this test writes.
module Dfreview.Host.PlanSpec (spec) where

import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString.Lazy qualified as BL
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Dfreview.Host.Plan (PlanBody (..), artifactSha256, artifactText, bodyAttempt, bodyChecks, bodyIssue, bodyQueued, bodyRun, bodyStart, parseBody)
import Dfreview.Json (sha256Hex)
import Test.Hspec

-- A body, as the sandbox job writes it --------------------------------------

artifact :: Text -> Value
artifact text =
  object
    [ "sha256" .= sha256Hex (TE.encodeUtf8 text)
    , "text" .= text
    ]

-- | The same artifact, but naming another text's digest.
wronglyDigested :: Text -> Value
wronglyDigested text =
  object
    [ "sha256" .= sha256Hex (TE.encodeUtf8 "another text")
    , "text" .= text
    ]

planValue :: Value -> Value -> Value -> Value
planValue start checks queued =
  object
    [ "issue" .= (7 :: Int)
    , "run" .= (42 :: Int)
    , "attempt" .= (2 :: Int)
    , "artifacts"
        .= object
          [ "start" .= start
          , "checks" .= checks
          , "queued" .= queued
          ]
    ]

validBytes :: BL.ByteString
validBytes = encode (planValue (artifact "start text") (artifact "checks text") (artifact "queued text"))

spec :: Spec
spec = do
  describe "parseBody" $ do
    it "reads the plan's numbers and each artifact with its text" $ do
      case parseBody (BL.toStrict validBytes) of
        Left problem -> expectationFailure (show problem)
        Right body -> do
          bodyIssue body `shouldBe` 7
          bodyRun body `shouldBe` 42
          bodyAttempt body `shouldBe` 2
          artifactText (bodyStart body) `shouldBe` "start text"
          artifactSha256 (bodyChecks body) `shouldBe` sha256Hex "checks text"
          artifactText (bodyQueued body) `shouldBe` "queued text"

    it "refuses a text that does not have the digest it names" $ do
      let bytes = encode (planValue (wronglyDigested "start text") (artifact "checks text") (artifact "queued text"))
      isLeft (parseBody (BL.toStrict bytes)) `shouldBe` True

    it "refuses an issue that is not a whole number" $ do
      let bytes = encode (object ["issue" .= (1.5 :: Double), "run" .= (1 :: Int), "attempt" .= (1 :: Int), "artifacts" .= object ["start" .= artifact "s", "checks" .= artifact "c", "queued" .= artifact "q"]])
      isLeft (parseBody (BL.toStrict bytes)) `shouldBe` True
