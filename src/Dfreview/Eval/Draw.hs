-- | The held-out draw: from the frame minus the ledger, the eligible
-- issues of each stratum in the order of @sha256("\<seed\>:\<issue
-- number\>")@, and the first issues of each stratum as many as the sizes
-- give. Pure: the same frame, ledger and seed give the same draw
-- (eval/METHOD.md sections 4 and 6).
module Dfreview.Eval.Draw
  ( -- * The draw
    rank
  , order
  , withTwins
  , milestoneKey
  , HeldOut (..)
  , draw
  , drawWithPlan
  ) where

import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.List (sort, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Eval.Draw.Plan
import Dfreview.Eval.Draw.Pool
import Dfreview.Eval.Frame
import Dfreview.Eval.Ledger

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

-- | The milestone key of an issue, which its twins share: the frame's, or
-- else that of a ledger entry that names the issue, as 'withTwins' reads
-- them. 'Nothing' when neither gives one.
milestoneKey :: Frame -> Ledger -> Int -> Maybe Text
milestoneKey frame ledger n = listToMaybe (inFrame <> named)
  where
    inFrame = [k | i <- frameIssues frame, frameIssueNumber i == n, Just k <- [frameIssueMilestone i]]
    named =
      [ k
      | e <- concatMap (fromMaybe [] . categoryEntries) (Map.elems (ledgerCategories ledger))
      , Just k <- [entryMilestone e]
      , n `elem` maybeToList (entryIssue e) <> fromMaybe [] (entryIssues e) <> fromMaybe [] (entryVia e)
      ]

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
