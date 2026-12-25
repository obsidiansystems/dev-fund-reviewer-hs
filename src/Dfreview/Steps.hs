-- | Steps that can fail with a reason: the next one starts only after one
-- that worked, and one that threw says why.
module Dfreview.Steps
  ( andThen
  , orWhy
  ) where

import Control.Exception (try)
import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.IO.Exception (ioe_description)

-- | Go on with the next step when this one worked.
andThen :: IO (Either Text a) -> (a -> IO (Either Text b)) -> IO (Either Text b)
andThen step next = step >>= either (pure . Left) next

infixr 1 `andThen`

-- | Run an action on the host's files. When it throws an IOException, 'Left'
-- says what could not be done, and why. The failure's path is left out, since
-- it can hold a plan's id.
orWhy :: Text -> IO a -> IO (Either Text a)
orWhy what action = first (\problem -> what <> ": " <> T.pack (ioe_description problem)) <$> try action
