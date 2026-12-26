-- | The frame: every past milestone issue of the Fund, with its kind, its
-- label from the board research, its first delivery comment and the
-- exclusion reasons copied from the ledger. It is @eval/labels.json@, the
-- population the held-out draw is taken from (eval/METHOD.md section 1).
module Dfreview.Eval.Frame
  ( -- * The frame and its issues
    Stratum (..)
  , Kind (..)
  , FrameLabel (..)
  , Confidence (..)
  , Delivery (..)
  , FrameIssue (..)
  , Frame (..)
  , readFrame
  , frameKeys

    -- * Reading times
  , parseInstant
  , formatInstant
  , parseDay
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict', genericParseJSON, genericToJSON, withText)
import Data.ByteString qualified as BS
import Data.Char (isDigit)
import Data.List (sortOn, tails)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, parseTimeM)
import Data.Time.Format (defaultTimeLocale)
import Data.Time.Format.ISO8601 (iso8601Show)
import Dfreview.Json (enumOptions, recordOptions)
import GHC.Generics (Generic)

-- | The two strata the draw is taken from. An issue that is neither (a
-- milestone closed without a delivery or an acceptance) is in no stratum.
data Stratum = Accepted | SentBack
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Stratum where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON Stratum where parseJSON = genericParseJSON (enumOptions "" '-')

-- | What an issue is. Only 'Project' and 'Da187Monthly' are in the pool;
-- the kinds outside it say why the bot never reviews them unasked.
data Kind = Project | Da187Monthly | DaMaintenance | NotAMilestone
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Kind where
  toJSON = \case
    Project -> "project"
    Da187Monthly -> "da-187-monthly"
    DaMaintenance -> "da-maintenance"
    NotAMilestone -> "not-a-milestone"

instance FromJSON Kind where
  parseJSON = withText "Kind" $ \case
    "project" -> pure Project
    "da-187-monthly" -> pure Da187Monthly
    "da-maintenance" -> pure DaMaintenance
    "not-a-milestone" -> pure NotAMilestone
    other -> fail ("unknown kind " <> T.unpack other)

-- | The board research's label. 'LabelClosedNotAccepted' is in no stratum.
data FrameLabel = LabelAccepted | LabelSentBack | LabelClosedNotAccepted
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON FrameLabel where
  toJSON = \case
    LabelAccepted -> "accepted"
    LabelSentBack -> "sent-back"
    LabelClosedNotAccepted -> "closed-not-accepted"

instance FromJSON FrameLabel where
  parseJSON = withText "FrameLabel" $ \case
    "accepted" -> pure LabelAccepted
    "sent-back" -> pure LabelSentBack
    "closed-not-accepted" -> pure LabelClosedNotAccepted
    other -> fail ("unknown label " <> T.unpack other)

-- | How sure the board research is of the label. Only high-confidence
-- labels are drawn (eval/METHOD.md section 3).
data Confidence = High | Medium
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Confidence where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON Confidence where parseJSON = genericParseJSON (enumOptions "" '-')

-- | The first delivery comment: what the bot sees the issue up to, and
-- what tells the draw that there is a report at all.
data Delivery = Delivery
  { deliveryId :: Int
  -- ^ The comment's id; the bot sees the issue up to and including it.
  , deliveryAt :: UTCTime
  , deliveryBy :: Text
  , deliveryEditedAfterT :: Maybe Bool
  -- ^ Edited after it was posted, so the bot sees the text as first posted.
  , deliveryEditedAfterReply :: Maybe Bool
  -- ^ Edited after someone else's first reply.
  , deliveryEarlier :: Maybe Int
  -- ^ Comments before it; above 0, the report may be an earlier one.
  , deliveryEarlierByAuthor :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Delivery where toJSON = genericToJSON (recordOptions "delivery")
instance FromJSON Delivery where parseJSON = genericParseJSON (recordOptions "delivery")

-- | One issue of the frame.
data FrameIssue = FrameIssue
  { frameIssueNumber :: Int
  , frameIssueTitle :: Maybe Text
  , frameIssueKind :: Kind
  , frameIssueClosed :: Maybe Text
  -- ^ The close date as the frame holds it, @YYYY-MM-DD@; 'Nothing' for an
  -- open milestone past its acceptance point.
  , frameIssueMilestone :: Maybe Text
  -- ^ @\<proposal PR\>/\<milestone\>@ from the title; monthly reports,
  -- tranches and tracker copies of one milestone share one.
  , frameIssueLabel :: Maybe FrameLabel
  , frameIssueConfidence :: Maybe Confidence
  , frameIssueNeverAccepted :: Maybe Bool
  , frameIssueDelivery :: Maybe Delivery
  , frameIssueExcluded :: Maybe [Text]
  -- ^ Copied from the ledger for readers; the draw reads the ledger itself.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON FrameIssue where toJSON = genericToJSON (recordOptions "frameIssue")
instance FromJSON FrameIssue where parseJSON = genericParseJSON (recordOptions "frameIssue")

-- | @eval/labels.json@.
data Frame = Frame
  { frameVersion :: Int
  , frameSnapshot :: Text
  -- ^ The day the frame was labelled, @2026-10-28@ for the first one.
  , frameMethod :: Maybe Text
  , frameIssues :: [FrameIssue]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Frame where toJSON = genericToJSON (recordOptions "frame")
instance FromJSON Frame where parseJSON = genericParseJSON (recordOptions "frame")

-- | Read a frame file, refusing one whose issue numbers are not whole.
readFrame :: FilePath -> IO (Either Text Frame)
readFrame path = do
  bytes <- BS.readFile path
  pure $ case eitherDecodeStrict' bytes of
    Left err -> Left (T.pack path <> ": " <> T.pack err)
    Right frame -> case checkFrame frame of
      [] -> Right frame{frameIssues = sortOn frameIssueNumber (frameIssues frame)}
      bad -> Left (T.pack path <> ": " <> T.intercalate "; " bad)

-- | Every issue number is a positive integer and listed once.
checkFrame :: Frame -> [Text]
checkFrame frame =
  [T.pack (show n) <> ": no issue number" | n <- map frameIssueNumber (frameIssues frame), n <= 0]
    <> [T.pack (show n) <> ": listed twice" | (n : more) <- tails (map frameIssueNumber (frameIssues frame)), n `elem` more]

-- | The issues of the frame that have a milestone key, each with its key.
frameKeys :: Frame -> [(Int, Text)]
frameKeys frame = [(frameIssueNumber i, k) | i <- frameIssues frame, Just k <- [frameIssueMilestone i]]

-- | An ISO 8601 time with an offset, @Z@ or @±hh:mm@, as GitHub writes one.
-- A time without an offset would be read in the machine's zone, so it is
-- refused.
parseInstant :: Text -> Maybe UTCTime
parseInstant text
  | not (validShape text) = Nothing
  | otherwise = case T.breakOnEnd "T" text of
      (_, rest)
        | 'Z' `T.elem` rest ->
            -- cut the trailing Z: %EZ reads a named zone, and a bare Z is
            -- UTC with an empty name only for %Z, which also reads offsets
            parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q" (T.unpack (T.dropEnd 1 text))
        | otherwise -> parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q%Ez" (T.unpack text)

-- | The shape of an ISO 8601 time: digits and the separators of one. This
-- keeps @parseInstant@ from reading a word as a time.
validShape :: Text -> Bool
validShape text =
  T.length text >= 16
    && T.all (\c -> isDigit c || c `T.elem` "T:.+-Z") text
    && T.count "T" text == 1
    && case T.uncons text of
      Just (c, _) -> isDigit c
      Nothing -> False

-- | The same time as an ISO string with Z, for files and for output.
formatInstant :: UTCTime -> Text
formatInstant = T.pack . iso8601Show

-- | A day as the frame's close dates hold one: @YYYY-MM-DD@, UTC midnight.
parseDay :: Text -> Maybe UTCTime
parseDay text
  | validShape text = Nothing
  | otherwise = parseTimeM True defaultTimeLocale "%F" (T.unpack text)
