-- | What a model's tokens cost, read from @config/prices.json@. A 'Usage' is
-- the tokens of an answer, and 'costUsd' turns those tokens into dollars at a
-- price.
module Dfreview.Config.Prices
  ( Price (..)
  , loadPrice
  , Usage (..)
  , costUsd
  ) where

import Data.Aeson (FromJSON (..), genericParseJSON, withObject, (.:))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (Root, loadJson)
import Dfreview.Json (recordOptions)
import GHC.Generics (Generic)

-- | US dollars per million tokens.
data Price = Price
  { priceInput :: Double
  , priceCacheWrite :: Double
  , priceCacheRead :: Double
  , priceOutput :: Double
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON Price where parseJSON = genericParseJSON (recordOptions "price")

newtype PriceTable = PriceTable (Map Text Price)

instance FromJSON PriceTable where
  parseJSON = withObject "prices" $ \o -> PriceTable <$> o .: "models"

-- | The price of a model from @config/prices.json@. A model with no price
-- there is never called, so this fails for one.
loadPrice :: Root -> Text -> IO Price
loadPrice root model = do
  PriceTable table <- loadJson root "config/prices.json"
  maybe (fail ("config/prices.json has no price for the model " <> T.unpack model)) pure (Map.lookup model table)

-- | Tokens of one model answer, or of many added up.
data Usage = Usage
  { usageInput :: Int
  , usageCacheWrite :: Int
  , usageCacheRead :: Int
  , usageOutput :: Int
  }
  deriving stock (Eq, Show, Generic)

instance Semigroup Usage where
  a <> b =
    Usage
      { usageInput = usageInput a + usageInput b
      , usageCacheWrite = usageCacheWrite a + usageCacheWrite b
      , usageCacheRead = usageCacheRead a + usageCacheRead b
      , usageOutput = usageOutput a + usageOutput b
      }

instance Monoid Usage where
  mempty = Usage{usageInput = 0, usageCacheWrite = 0, usageCacheRead = 0, usageOutput = 0}

-- | What a model's token usage costs in US dollars at its price.
costUsd :: Price -> Usage -> Double
costUsd price usage =
  ( fromIntegral (usageInput usage) * priceInput price
      + fromIntegral (usageCacheWrite usage) * priceCacheWrite price
      + fromIntegral (usageCacheRead usage) * priceCacheRead price
      + fromIntegral (usageOutput usage) * priceOutput price
  )
    / 1e6
