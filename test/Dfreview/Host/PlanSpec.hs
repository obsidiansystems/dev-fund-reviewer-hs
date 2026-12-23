-- | 'Dfreview.Host.Plan.parseBody': a plan's fields and each artifact's
-- text against the digest its job gave, on small bodies this test writes.
-- Also the commit a plan names, and which commits the host takes.
module Dfreview.Host.PlanSpec (spec) where

import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString.Lazy qualified as BL
import Data.Either (fromLeft, isLeft)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Host.Plan (PlanBody (..), artifactSha256, artifactText, bodyAttempt, bodyChecks, bodyIssue, bodyQueued, bodyRun, bodyStart, commitRefusal, parseBody, planCommit)
import Dfreview.Json (sha256Hex)
import Dfreview.Types.Run (BotInfo (..))
import Test.Hspec

-- A body, as the sandbox job writes it --------------------------------------

artifact :: Text -> Value
artifact text = digestedAs (sha256Hex (TE.encodeUtf8 text)) text

-- | An artifact that names this digest, which need not be its text's.
digestedAs :: Text -> Text -> Value
digestedAs digest text = object ["sha256" .= digest, "text" .= text]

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
      let bytes = encode (planValue (digestedAs (sha256Hex "another text") "start text") (artifact "checks text") (artifact "queued text"))
      isLeft (parseBody (BL.toStrict bytes)) `shouldBe` True

    it "refuses a digest that is not 64 hex characters in lower case, and says so" $ do
      let named digest = parseBody (BL.toStrict (encode (planValue (digestedAs digest "start text") (artifact "checks text") (artifact "queued text"))))
      map (fromLeft "taken" . named) [T.replicate 63 "a", T.replicate 64 "A", T.replicate 63 "a" <> "g"]
        `shouldSatisfy` all (T.isInfixOf " is not given as a 64-hex sha256 and its text")

    it "refuses an issue that is not a whole number" $ do
      let bytes = encode (object ["issue" .= (1.5 :: Double), "run" .= (1 :: Int), "attempt" .= (1 :: Int), "artifacts" .= object ["start" .= artifact "s", "checks" .= artifact "c", "queued" .= artifact "q"]])
      isLeft (parseBody (BL.toStrict bytes)) `shouldBe` True

  describe "planCommit" $ do
    let startNaming commit = TE.decodeUtf8 (BL.toStrict (encode (object ["issue" .= (7 :: Int), "bot" .= BotInfo{botLogin = "dev-fund-reviewer[bot]", botCommit = commit, botVersion = "0.3.0"}])))
        planWith start = parseBody (BL.toStrict (encode (planValue (artifact start) (artifact "checks text") (artifact "queued text"))))

    it "is the commit of the bot that start.json names" $
      fmap planCommit (planWith (startNaming here)) `shouldBe` Right (Just here)

    it "is nothing when start.json names no full commit" $ do
      fmap planCommit (planWith (startNaming "")) `shouldBe` Right Nothing
      fmap planCommit (planWith (startNaming "abc123")) `shouldBe` Right Nothing
      fmap planCommit (planWith "not JSON") `shouldBe` Right Nothing

  describe "commitRefusal" $ do
    it "takes a plan of the host's own commit" $
      commitRefusal (Just here) (Just here) `shouldBe` Nothing

    it "refuses a plan of another commit, and names both" $
      commitRefusal (Just here) (Just there) `shouldBe` Just ("The plan was made by the bot at commit " <> there <> ", and this test host was built from commit " <> here <> ".")

    it "refuses every plan when the host knows no commit of its own" $
      commitRefusal Nothing (Just here) `shouldSatisfy` (/= Nothing)

    it "refuses a plan that names no commit" $
      commitRefusal (Just here) Nothing `shouldSatisfy` (/= Nothing)

here, there :: Text
here = T.replicate 40 "a"
there = T.replicate 40 "b"
