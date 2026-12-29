-- | @dfreview.findings/1@: the one file a review step writes into the run
-- folder, with what the step found and the places that show it
-- (@docs/steps.md@). A step is written apart from the bot, so this reader
-- is strict: where the readers of the bot's own files pass over a field
-- they do not know, this one refuses it.
module Dfreview.Types.Findings
  ( Rating (..)
  , Finding (..)
  , Findings (..)
  ) where

import Control.Monad (unless, when, zipWithM)
import Data.Aeson (FromJSON (..), Object, ToJSON (..), Value (..), genericParseJSON, withObject, (.:))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (JSONPathElement (..), Parser, (<?>))
import Data.Char (isControl)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Json (enumOptions)
import Dfreview.Types.Claim (ClaimInput, claimType)
import GHC.Generics (Generic)

-- | How much a finding matters. The proposal rates each finding critical,
-- high, medium or low.
data Rating = Critical | High | Medium | Low
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance FromJSON Rating where parseJSON = genericParseJSON (enumOptions "" '-')

-- | One thing a step found.
data Finding = Finding
  { findingKey :: Text
  -- ^ Its name within the step, the same on every run that finds it.
  , findingSeverity :: Rating
  , findingStatement :: Text
  -- ^ What the claims show, in one sentence.
  , findingClaims :: [ClaimInput]
  -- ^ The places that show it, which code opens without a model.
  }
  deriving stock (Eq, Show)

instance FromJSON Finding where
  parseJSON = withObject "finding" $ \o -> do
    onlyFields ["key", "severity", "statement", "claims"] o
    key <- o .: "key"
    unless (isName (\c -> lower c || digit c) 64 key) $
      fail "a key is 1 to 64 lower-case letters, digits and hyphens, and starts with a letter or a digit" <?> Key "key"
    severity <- o .: "severity"
    statement <- o .: "statement"
    unless (oneLine statement) $
      fail "a statement is one line of 1 to 200 characters, with no control character" <?> Key "statement"
    values <- o .: "claims"
    when (null values || length values > 10) $
      fail "a finding has 1 to 10 claims" <?> Key "claims"
    claims <- zipWithM (\i value -> stepClaim value <?> Index i <?> Key "claims") [0 ..] values
    pure Finding{findingKey = key, findingSeverity = severity, findingStatement = statement, findingClaims = claims}

-- | A findings file: what one step found, an empty list when it found
-- nothing.
data Findings = Findings
  { findingsStep :: Text
  -- ^ The step's name.
  , findingsFindings :: [Finding]
  }
  deriving stock (Eq, Show)

instance FromJSON Findings where
  parseJSON = withObject "findings file" $ \o -> do
    onlyFields ["schema", "step", "findings"] o
    schema <- o .: "schema" :: Parser Text
    unless (schema == "dfreview.findings/1") $
      fail "the schema is dfreview.findings/1" <?> Key "schema"
    step <- o .: "step"
    unless (isName lower 40 step) $
      fail "a step's name is 1 to 40 lower-case letters, digits and hyphens, and starts with a letter" <?> Key "step"
    findings <- o .: "findings"
    when (length findings > 50) $
      fail "a file has at most 50 findings" <?> Key "findings"
    let keys = map findingKey findings
    case [(i, key) | (i, key) <- zip [0 ..] keys, key `elem` take i keys] of
      (i, key) : _ -> fail ("an earlier finding has the key " <> T.unpack key) <?> Key "key" <?> Index i <?> Key "findings"
      [] -> pure Findings{findingsStep = step, findingsFindings = findings}

-- | A claim a finding may cite: a place in the delivery, in the
-- milestone's texts, or in what the bot ran and checked.
stepClaim :: Value -> Parser ClaimInput
stepClaim = withObject "claim" $ \o -> do
  claim <- parseJSON (Object o)
  when (claimType claim `elem` notCited) $
    fail ("a finding does not cite " <> T.unpack (claimType claim)) <?> Key "type"
  -- The fields of a claim are those the bot writes for its kind.
  let written = case toJSON claim of
        Object fields -> KeyMap.keys fields
        _ -> []
  onlyFields written o
  pure claim

-- | The kinds of claim a finding does not cite: a web page, a comment of
-- another account, a Scan answer, and a claim that names no place.
notCited :: [Text]
notCited = ["URL_TEXT", "DELIVERED_PAGE", "COMMENT_TEXT", "SCAN_FACT", "NOT_VERIFIABLE"]

-- | Fail at the first field of an object that is not one of these, so that
-- a field the bot does not read is never passed over.
onlyFields :: [KeyMap.Key] -> Object -> Parser ()
onlyFields known o = case filter (`notElem` known) (KeyMap.keys o) of
  [] -> pure ()
  unknown : _ -> fail "dfreview.findings/1 has no such field" <?> Key unknown

-- | 1 to @most@ lower-case letters, digits and hyphens, of which the first
-- passes @starts@.
isName :: (Char -> Bool) -> Int -> Text -> Bool
isName starts most name = case T.uncons name of
  Just (c, _) -> starts c && T.length name <= most && T.all (\x -> lower x || digit x || x == '-') name
  Nothing -> False

-- | 1 to 200 characters on one line: no control character, and no line or
-- paragraph separator.
oneLine :: Text -> Bool
oneLine text = not (T.null text) && T.length text <= 200 && not (T.any breaks text)
  where
    breaks c = isControl c || c `elem` ['\x2028', '\x2029']

-- | An ASCII lower-case letter, and an ASCII digit.
lower, digit :: Char -> Bool
lower c = c >= 'a' && c <= 'z'
digit c = c >= '0' && c <= '9'
