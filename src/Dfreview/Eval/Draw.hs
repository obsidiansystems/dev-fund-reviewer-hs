-- | The held-out draw: from the frame minus the ledger, the eligible
-- issues of each stratum in the order of @sha256("\<seed\>:\<issue
-- number\>")@, and the first issues of each stratum as many as the sizes
-- give. Pure: the same frame, ledger and seed give the same draw
-- (eval/METHOD.md sections 3 to 5).
module Dfreview.Eval.Draw
  ( -- * The draw
    rank
  , order
  , withTwins
  , milestoneKey
  , milestoneKeys
  , HeldOut (..)
  , draw
  , drawWithPlan
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Foldable (fold)
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Eval.Draw.Plan
import Dfreview.Eval.Draw.Pool
import Dfreview.Eval.Frame
import Dfreview.Eval.Ledger
import Dfreview.Json (sha256Hex)
import Dfreview.Text (isHex)

-- | The salted hash that orders a stratum: @sha256("\<seed\>:\<n\>")@, as
-- lower-case hex.
rank :: Text -> Int -> Text
rank seed n = sha256Hex (TE.encodeUtf8 (seed <> ":" <> T.pack (show n)))

-- | Issue numbers in draw order for a seed; ties, which do not happen in
-- practice, go by issue number.
order :: Text -> [Int] -> [Int]
order seed = sortOn (\n -> (rank seed n, n))

-- | The issues with every other issue of their milestones: frame issues
-- with the same key, and twins outside the frame that ledger entries with
-- that key name. Using a twin uses the milestone. Outside the frame, an
-- issue has a key only from a ledger entry that names it.
withTwins :: [Int] -> Frame -> Ledger -> [Int]
withTwins numbers frame ledger = Set.toAscList out
  where
    want = Set.fromList numbers
    keyed = keyedIssues frame ledger
    keys = Set.fromList [k | (n, k) <- keyed, Set.member n want]
    out = Set.union want (Set.fromList extra)
    extra = [n | (n, k) <- keyed, Set.member k keys]

-- | The milestone key of an issue, which its twins share: the frame's, or
-- else that of a ledger entry that names the issue, as 'withTwins' reads
-- them. 'Nothing' when neither gives one.
milestoneKey :: Frame -> Ledger -> Int -> Maybe Text
milestoneKey frame ledger n = Map.lookup n (milestoneKeys frame ledger)

-- | 'milestoneKey' of every issue that has one, built once: the frame's key
-- wins over a ledger entry's.
milestoneKeys :: Frame -> Ledger -> Map Int Text
milestoneKeys frame ledger = Map.fromListWith (\_ first -> first) (keyedIssues frame ledger)

-- | The issues that have a milestone key, each with its key: the frame's
-- first, then every issue that a ledger entry with a key names.
keyedIssues :: Frame -> Ledger -> [(Int, Text)]
keyedIssues frame ledger =
  frameKeys frame
    <> [ (n, k)
       | e <- ledgerEntries ledger
       , Just k <- [entryMilestone e]
       , n <- entryIssueNumbers e <> fold (entryVia e)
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
  , heldOutDrawn :: PerStratum [Int]
  -- ^ The held-out issues of each stratum, in number order.
  , heldOutGuard :: [Int]
  -- ^ The held-out issues and their twins: what the guard keeps out of the
  -- folders the bot learns from.
  , heldOutOrder :: PerStratum [Int]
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
      , "heldOut" .= heldOutDrawn d
      , "guard" .= heldOutGuard d
      , "order" .= heldOutOrder d
      , "refused" .= heldOutRefused d
      ]

instance FromJSON HeldOut where
  parseJSON = withObject "HeldOut" $ \o ->
    HeldOut
      <$> o .: "seed"
      <*> o .: "plan"
      <*> o .: "frame"
      <*> o .: "ledger"
      <*> o .: "sizes"
      <*> o .: "heldOut"
      <*> o .: "guard"
      <*> o .: "order"
      <*> o .: "refused"

-- | The draw for a seed under the default plan, or what the pool lacks.
draw :: Text -> Frame -> Ledger -> Either Text HeldOut
draw = drawWithPlan defaultPlan

-- | The draw for a seed under a plan. A seed that is not a hex string is
-- refused: the draw is taken only from a published beacon value.
drawWithPlan :: Plan -> Text -> Frame -> Ledger -> Either Text HeldOut
drawWithPlan plan seed frame ledger
  | not (validSeed seed) = Left "no seed: the draw needs the published beacon value (eval/METHOD.md section 4)"
  | otherwise = do
      let p = pool plan frame ledger
      z <- drawSizes plan (eligibleCounts p)
      let ordered = order seed . map frameIssueNumber <$> poolStrata p
          drawn = (\k -> sort . take k) <$> sizesPerStratum z <*> ordered
      pure
        HeldOut
          { heldOutSeed = seed
          , heldOutPlan = plan
          , heldOutFrame = frameSnapshot frame
          , heldOutLedger = ledgerUpdated ledger
          , heldOutSizes = z
          , heldOutDrawn = drawn
          , heldOutGuard = withTwins (fold drawn) frame ledger
          , heldOutOrder = ordered
          , heldOutRefused = poolRefused p
          }

-- | 64 lower-case hex digits, as the beacon's randomness is written.
validSeed :: Text -> Bool
validSeed = isHex 64
