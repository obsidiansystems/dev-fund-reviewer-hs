-- | The frame: every past milestone issue of the Fund, with its kind, its
-- label from the board research, its first delivery comment and the
-- exclusion reasons copied from the ledger. It is @eval/labels.json@, the
-- population the held-out draw is taken from (eval/METHOD.md section 1).
module Dfreview.Eval.Frame
  ( -- * The frame and its issues
    Stratum (..)
  , Kind (..)
  , kindName
  , FrameLabel (..)
  , labelName
  , labelStratum
  , Confidence (..)
  , confidenceName
  , Delivery (..)
  , FrameIssue (..)
  , Frame (..)
  , readFrame
  , decodeFrame
  , frameIssue
  , frameKeys

    -- * Reading times
  , parseInstant
  , formatInstant
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict', genericParseJSON, genericToJSON)
import Data.ByteString qualified as BS
import Data.List (find, sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, zonedTimeToUTC)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import Dfreview.Json (enumOptions, enumParseJSON, enumToJSON, recordOptions)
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

-- | The kind's name, as @eval/labels.json@ writes it.
kindName :: Kind -> Text
kindName = \case
  Project -> "project"
  Da187Monthly -> "da-187-monthly"
  DaMaintenance -> "da-maintenance"
  NotAMilestone -> "not-a-milestone"

instance ToJSON Kind where toJSON = enumToJSON kindName
instance FromJSON Kind where parseJSON = enumParseJSON "kind" kindName

-- | The board research's label. 'LabelClosedNotAccepted' is in no stratum.
data FrameLabel = LabelAccepted | LabelSentBack | LabelClosedNotAccepted
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

-- | The label's name, as @eval/labels.json@ writes it.
labelName :: FrameLabel -> Text
labelName = \case
  LabelAccepted -> "accepted"
  LabelSentBack -> "sent-back"
  LabelClosedNotAccepted -> "closed-not-accepted"

instance ToJSON FrameLabel where toJSON = enumToJSON labelName
instance FromJSON FrameLabel where parseJSON = enumParseJSON "label" labelName

-- | The stratum a label puts an issue in, whatever its confidence.
labelStratum :: FrameLabel -> Maybe Stratum
labelStratum = \case
  LabelAccepted -> Just Accepted
  LabelSentBack -> Just SentBack
  LabelClosedNotAccepted -> Nothing

-- | How sure the board research is of the label, least sure first, so that
-- @c >= lowest@ reads "at least as sure as @lowest@". Only high-confidence
-- labels are drawn (eval/METHOD.md section 3).
data Confidence = Medium | High
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

-- | The confidence's name, as @eval/labels.json@ writes it.
confidenceName :: Confidence -> Text
confidenceName = \case
  Medium -> "medium"
  High -> "high"

instance ToJSON Confidence where toJSON = enumToJSON confidenceName
instance FromJSON Confidence where parseJSON = enumParseJSON "confidence" confidenceName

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

-- | @eval/labels.json@. A frame read by 'readFrame' holds its issues in
-- issue-number order, each number once.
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

-- | Read a frame file, refusing one whose issue numbers are not positive or
-- not unique. The issues come back in issue-number order.
readFrame :: FilePath -> IO (Either Text Frame)
readFrame path = decodeFrame path <$> BS.readFile path

-- | 'readFrame' without the read: the bytes of a frame file, and the path
-- its errors name.
decodeFrame :: FilePath -> BS.ByteString -> Either Text Frame
decodeFrame path bytes = case eitherDecodeStrict' bytes of
  Left err -> Left (T.pack path <> ": " <> T.pack err)
  Right frame -> case checkFrame frame of
    [] -> Right frame{frameIssues = sortOn frameIssueNumber (frameIssues frame)}
    bad -> Left (T.pack path <> ": " <> T.intercalate "; " bad)

-- | What is wrong with a frame's issue numbers: each one that is not
-- positive, and each one listed more than once (named once).
checkFrame :: Frame -> [Text]
checkFrame frame =
  [showNumber n <> ": not a positive issue number" | n <- numbers, n <= 0]
    <> [showNumber n <> ": listed " <> showNumber k <> " times" | (n, k) <- Map.toAscList counts, k > 1]
  where
    numbers = map frameIssueNumber (frameIssues frame)
    counts = Map.fromListWith (+) [(n, 1 :: Int) | n <- numbers]
    showNumber = T.pack . show

-- | The frame's issue with this number, if it has one.
frameIssue :: Frame -> Int -> Maybe FrameIssue
frameIssue frame n = find ((== n) . frameIssueNumber) (frameIssues frame)

-- | The issues of the frame that have a milestone key, each with its key.
frameKeys :: Frame -> [(Int, Text)]
frameKeys frame = [(frameIssueNumber i, k) | i <- frameIssues frame, Just k <- [frameIssueMilestone i]]

-- | An ISO 8601 time with an offset, @Z@ or @±hh:mm@, as GitHub writes one.
-- A time without an offset would be read in the machine's zone, so it is
-- refused.
parseInstant :: Text -> Maybe UTCTime
parseInstant text = iso8601ParseM s <|> (zonedTimeToUTC <$> iso8601ParseM s)
  where
    s = T.unpack text

-- | The same time as an ISO string with Z, for files and for output.
formatInstant :: UTCTime -> Text
formatInstant = T.pack . iso8601Show
