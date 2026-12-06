-- | The held-out draw: from the frame minus the ledger, the eligible
-- issues of each stratum in the order of @sha256("\<seed\>:\<issue
-- number\>")@, and the first issues of each stratum as many as the sizes
-- give. Pure: the same frame, ledger and seed give the same draw
-- (eval/METHOD.md sections 4 and 6).
module Dfreview.Eval.Draw
  ( -- * The plan
    Plan (..)
  , defaultPlan

    -- * The pool
  , RefusalReason (..)
  , refusalName
  , Refused (..)
  , stratumOf
  , Pool (..)
  , pool
  , Sizes (..)
  , sizes

    -- * The draw
  , rank
  , order
  , withTwins
  , HeldOut (..)
  , draw
  , drawWithPlan
  ) where

import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (String), genericParseJSON, genericToJSON, object, withObject, withText, (.:), (.=))
import Data.List (sort, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Eval.Frame
import Dfreview.Eval.Ledger
import Dfreview.Json (recordOptions)
import GHC.Generics (Generic)

-- | What the draw holds, as @eval/METHOD.md@ fixes it.
data Plan = Plan
  { planTotal :: Int
  , planSentBackCap :: Int
  -- ^ The sent-back stratum takes every eligible issue up to this many;
  -- accepted fills the rest.
  , planSentBackMin :: Int
  -- ^ The draw stops below this many eligible sent-back issues: without
  -- them the eval has no catch share.
  , planMinAccepted :: Confidence
  , planMinSentBack :: Confidence
  -- ^ The lowest confidence each stratum draws. Section 5, step 5, may
  -- lower the sent-back one; the accepted stratum stays high-only.
  , planInScope :: [Kind]
  }
  deriving stock (Eq, Show)

-- | The plan of eval/METHOD.md: 20 issues, up to 10 sent back, at least 1.
defaultPlan :: Plan
defaultPlan =
  Plan
    { planTotal = 20
    , planSentBackCap = 10
    , planSentBackMin = 1
    , planMinAccepted = High
    , planMinSentBack = High
    , planInScope = [Project, Da187Monthly]
    }

-- | Why an issue is not in the pool, in the order the pool refuses.
data RefusalReason
  = -- | Any category of the ledger.
    RefExcluded
  | -- | Another issue of the same milestone key is used.
    RefSameMilestone
  | -- | A kind outside the pool.
    RefOutOfScope
  | -- | A label in neither stratum.
    RefNoStratum
  | -- | A confidence below the stratum's plan.
    RefLowConfidence
  | -- | No delivery comment, or none with a comment id.
    RefNoDelivery
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The reason's name, as @eval/heldout.json@ writes it.
refusalName :: RefusalReason -> Text
refusalName = \case
  RefExcluded -> "excluded"
  RefSameMilestone -> "same-milestone"
  RefOutOfScope -> "out-of-scope"
  RefNoStratum -> "no-stratum"
  RefLowConfidence -> "low-confidence"
  RefNoDelivery -> "no-delivery"

instance ToJSON RefusalReason where toJSON = String . refusalName

instance FromJSON RefusalReason where
  parseJSON = withText "RefusalReason" $ \name ->
    maybe (fail ("unknown refusal reason " <> T.unpack name)) pure (lookup name [(refusalName r, r) | r <- [minBound .. maxBound]])

-- | An issue the pool refuses, with its first reason and any detail.
data Refused = Refused
  { refusedNumber :: Int
  , refusedReason :: RefusalReason
  , refusedDetail :: Maybe [Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Refused where toJSON = genericToJSON (recordOptions "refused")
instance FromJSON Refused where parseJSON = genericParseJSON (recordOptions "refused")

-- | Which stratum the plan draws an issue from: the label of one, at the
-- plan's lowest confidence for that stratum or above, and nothing else.
stratumOf :: Plan -> FrameIssue -> Maybe Stratum
stratumOf plan issue = case frameIssueLabel issue of
  Just LabelAccepted
    | admitted (planMinAccepted plan) -> Just Accepted
  Just LabelSentBack
    | admitted (planMinSentBack plan) -> Just SentBack
  _ -> Nothing
  where
    -- High is the first constructor, so "at least as confident" is @<=@.
    admitted lowest = maybe False (<= lowest) (frameIssueConfidence issue)

-- | The eligible issues of each stratum, in frame order, and every other
-- issue with the first reason it is refused.
data Pool = Pool
  { poolAccepted :: [FrameIssue]
  , poolSentBack :: [FrameIssue]
  , poolRefused :: [Refused]
  }
  deriving stock (Eq, Show)

-- | The pool of a frame and a ledger under a plan. Issues are read in
-- number order, and each is refused with its first reason.
pool :: Plan -> Frame -> Ledger -> Pool
pool plan frame ledger =
  foldl step Pool{poolAccepted = [], poolSentBack = [], poolRefused = []} (sortOn frameIssueNumber (frameIssues frame))
  where
    excl = exclusionsOf ledger
    usedSet = used ledger
    twins =
      Map.fromListWith
        (<>)
        [(k, [frameIssueNumber i]) | i <- frameIssues frame, Just k <- [frameIssueMilestone i]]
    step p issue
      | Just cats <- Map.lookup n excl = refuse RefExcluded (Just cats)
      | not (null via) = refuse RefSameMilestone (Just (map (T.pack . show) via))
      | frameIssueKind issue `notElem` planInScope plan = refuse RefOutOfScope (Just [kindName])
      | frameIssueLabel issue `notElem` [Just LabelAccepted, Just LabelSentBack] = refuse RefNoStratum (Just [labelName])
      | otherwise = case stratumOf plan issue of
          Nothing -> refuse RefLowConfidence (Just [confName])
          Just _ | not delivered -> refuse RefNoDelivery Nothing
          Just Accepted -> p{poolAccepted = poolAccepted p <> [issue]}
          Just SentBack -> p{poolSentBack = poolSentBack p <> [issue]}
      where
        refuse reason detail =
          p{poolRefused = poolRefused p <> [Refused{refusedNumber = n, refusedReason = reason, refusedDetail = detail}]}
        n = frameIssueNumber issue
        via = [t | Just k <- [frameIssueMilestone issue], t <- fromMaybe [] (Map.lookup k twins), t /= n, Set.member t usedSet]
        kindName = case frameIssueKind issue of
          Project -> "project"
          Da187Monthly -> "da-187-monthly"
          DaMaintenance -> "da-maintenance"
          NotAMilestone -> "not-a-milestone"
        labelName = case frameIssueLabel issue of
          Just LabelAccepted -> "accepted"
          Just LabelSentBack -> "sent-back"
          Just LabelClosedNotAccepted -> "closed-not-accepted"
          Nothing -> "none"
        confName = case frameIssueConfidence issue of
          Just High -> "high"
          Just Medium -> "medium"
          Nothing -> "none"
        delivered = case frameIssueDelivery issue of
          Just d -> deliveryId d > 0
          Nothing -> False

-- | How many of each stratum the draw takes.
data Sizes = Sizes
  { sizesAccepted :: Int
  , sizesSentBack :: Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Sizes where toJSON = genericToJSON (recordOptions "sizes")
instance FromJSON Sizes where parseJSON = genericParseJSON (recordOptions "sizes")

-- | The stratum sizes for the eligible counts (METHOD section 4). Left
-- when the pool cannot fill the plan, or holds too few sent-back issues.
sizes :: Plan -> Sizes -> Either Text Sizes
sizes plan eligible
  | sentBack < planSentBackMin plan =
      Left
        ( "the frame has "
            <> count (sizesSentBack eligible)
            <> " eligible sent-back issues; the draw needs at least "
            <> count (planSentBackMin plan)
            <> ", or the eval has no catch share. See eval/METHOD.md section 5."
        )
  | accepted > sizesAccepted eligible =
      Left
        ( "the frame has "
            <> count (sizesSentBack eligible)
            <> " eligible sent-back and "
            <> count (sizesAccepted eligible)
            <> " eligible accepted issues; "
            <> count (planTotal plan)
            <> " are needed ("
            <> count sentBack
            <> " sent-back and "
            <> count accepted
            <> " accepted). See eval/METHOD.md section 5."
        )
  | otherwise = Right Sizes{sizesAccepted = accepted, sizesSentBack = sentBack}
  where
    sentBack = min (planSentBackCap plan) (sizesSentBack eligible)
    accepted = planTotal plan - sentBack
    count = T.pack . show

-- | The salted hash that orders a stratum: @sha256("\<seed\>:\<n\>")@, as
-- lower-case hex.
rank :: Text -> Int -> Text
rank seed n = T.pack (show (hash (TE.encodeUtf8 (seed <> ":" <> T.pack (show n))) :: Digest SHA256))

-- | Issue numbers in draw order for a seed; ties, which do not happen in
-- practice, go by issue number.
order :: Text -> [Int] -> [Int]
order seed numbers =
  map fst (sortOn snd [(n, (rank seed n, n)) | n <- numbers])

-- | The issues with every other issue of their milestones: frame issues
-- with the same key, and twins outside the frame that ledger entries with
-- that key name. Using a twin uses the milestone. Outside the frame, an
-- issue has a key only from a ledger entry that names it.
withTwins :: [Int] -> Frame -> Ledger -> [Int]
withTwins numbers frame ledger = Set.toAscList out
  where
    want = Set.fromList numbers
    frameKeys = Set.fromList [k | i <- frameIssues frame, Set.member (frameIssueNumber i) want, Just k <- [frameIssueMilestone i]]
    keyed =
      [ (entryMilestone e, maybeToList (entryIssue e) <> fromMaybe [] (entryIssues e) <> fromMaybe [] (entryVia e))
      | e <- concatMap (fromMaybe [] . categoryEntries) (Map.elems (ledgerCategories ledger))
      , Just _ <- [entryMilestone e]
      ]
    ledgerKeys = Set.fromList [k | (Just k, ns) <- keyed, any (`Set.member` want) ns]
    keys = frameKeys <> ledgerKeys
    out = Set.union want (Set.fromList extra)
    extra =
      [frameIssueNumber i | i <- frameIssues frame, Just k <- [frameIssueMilestone i], Set.member k keys]
        <> concat [ns | (Just k, ns) <- keyed, Set.member k keys]

-- | The draw, as @eval/heldout.json@ holds it.
data HeldOut = HeldOut
  { heldOutSeed :: Text
  , heldOutPlan :: Plan
  , heldOutFrame :: Text
  -- ^ The frame's snapshot the draw was made from.
  , heldOutLedger :: Text
  -- ^ The ledger's @updated@ the draw was made from.
  , heldOutSizes :: Sizes
  , heldOutAccepted :: [Int]
  , heldOutSentBack :: [Int]
  , heldOutGuard :: [Int]
  -- ^ The held-out issues and their twins: what the guard keeps out of the
  -- folders the bot learns from.
  , heldOutOrderAccepted :: [Int]
  , heldOutOrderSentBack :: [Int]
  -- ^ The whole hash order of each stratum; a drawn issue found unusable
  -- is replaced by the next one.
  , heldOutRefused :: [Refused]
  }
  deriving stock (Eq, Show)

instance ToJSON HeldOut where
  toJSON d =
    object
      [ "seed" .= heldOutSeed d
      , "plan" .= heldOutPlan d
      , "frame" .= heldOutFrame d
      , "ledger" .= heldOutLedger d
      , "sizes" .= heldOutSizes d
      , "heldOut" .= object ["accepted" .= heldOutAccepted d, "sent-back" .= heldOutSentBack d]
      , "guard" .= heldOutGuard d
      , "order" .= object ["accepted" .= heldOutOrderAccepted d, "sent-back" .= heldOutOrderSentBack d]
      , "refused" .= heldOutRefused d
      ]

instance FromJSON HeldOut where
  parseJSON = withObject "HeldOut" $ \o -> do
    heldOut <- o .: "heldOut"
    drawOrder <- o .: "order"
    seed <- o .: "seed"
    plan <- o .: "plan"
    frame <- o .: "frame"
    ledger <- o .: "ledger"
    sizes' <- o .: "sizes"
    accepted <- heldOut .: "accepted"
    sentBack <- heldOut .: "sent-back"
    guard' <- o .: "guard"
    orderAccepted <- drawOrder .: "accepted"
    orderSentBack <- drawOrder .: "sent-back"
    refused <- o .: "refused"
    pure
      HeldOut
        { heldOutSeed = seed
        , heldOutPlan = plan
        , heldOutFrame = frame
        , heldOutLedger = ledger
        , heldOutSizes = sizes'
        , heldOutAccepted = accepted
        , heldOutSentBack = sentBack
        , heldOutGuard = guard'
        , heldOutOrderAccepted = orderAccepted
        , heldOutOrderSentBack = orderSentBack
        , heldOutRefused = refused
        }

instance ToJSON Plan where
  toJSON plan =
    object
      [ "total" .= planTotal plan
      , "sentBackCap" .= planSentBackCap plan
      , "sentBackMin" .= planSentBackMin plan
      , "minConfidence" .= object ["accepted" .= planMinAccepted plan, "sent-back" .= planMinSentBack plan]
      , "inScope" .= planInScope plan
      ]

instance FromJSON Plan where
  parseJSON = withObject "Plan" $ \o -> do
    conf <- o .: "minConfidence"
    total <- o .: "total"
    cap <- o .: "sentBackCap"
    minimum' <- o .: "sentBackMin"
    minAccepted <- conf .: "accepted"
    minSentBack <- conf .: "sent-back"
    inScope <- o .: "inScope"
    pure
      Plan
        { planTotal = total
        , planSentBackCap = cap
        , planSentBackMin = minimum'
        , planMinAccepted = minAccepted
        , planMinSentBack = minSentBack
        , planInScope = inScope
        }

-- | The draw for a seed under the default plan, or what the pool lacks.
draw :: Text -> Frame -> Ledger -> Either Text HeldOut
draw = drawWithPlan defaultPlan

-- | The draw for a seed under a plan. A seed that is not a hex string is
-- refused: the draw is taken only from a published beacon value.
drawWithPlan :: Plan -> Text -> Frame -> Ledger -> Either Text HeldOut
drawWithPlan plan seed frame ledger
  | not (validSeed seed) = Left "no seed: the draw needs the published beacon value (eval/METHOD.md section 6)"
  | otherwise = do
      let p = pool plan frame ledger
      z <- sizes plan Sizes{sizesAccepted = length (poolAccepted p), sizesSentBack = length (poolSentBack p)}
      let ordA = order seed (map frameIssueNumber (poolAccepted p))
          ordS = order seed (map frameIssueNumber (poolSentBack p))
          heldA = sort (take (sizesAccepted z) ordA)
          heldS = sort (take (sizesSentBack z) ordS)
      pure
        HeldOut
          { heldOutSeed = seed
          , heldOutPlan = plan
          , heldOutFrame = frameSnapshot frame
          , heldOutLedger = ledgerUpdated ledger
          , heldOutSizes = z
          , heldOutAccepted = heldA
          , heldOutSentBack = heldS
          , heldOutGuard = withTwins (heldA <> heldS) frame ledger
          , heldOutOrderAccepted = ordA
          , heldOutOrderSentBack = ordS
          , heldOutRefused = poolRefused p
          }

-- | 64 lower-case hex digits, as the beacon's randomness is written.
validSeed :: Text -> Bool
validSeed seed =
  T.length seed == 64
    && T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) seed
