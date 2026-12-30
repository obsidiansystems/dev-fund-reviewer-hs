-- | Reading values out of TOML files such as @Cargo.toml@ and
-- @pyproject.toml@. The parsing is the @toml-parser@ library's; this module
-- only looks values up by their path of keys.
module Dfreview.Toml
  ( Table
  , parseToml
  , textAt
  , textsAt
  , keysAt
  , tablesAt
  ) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Toml qualified
import Toml.Semantics.Types (Table, Table' (..), Value, forgetTableAnns)

-- | A TOML document, or 'Nothing' when the text is not valid TOML.
parseToml :: Text -> Maybe Table
parseToml = either (const Nothing) (Just . forgetTableAnns) . Toml.parse

-- | The value at a path of keys, each key a table inside the one before.
valueAt :: [Text] -> Table -> Maybe Value
valueAt path (MkTable entries) = case path of
  [] -> Nothing
  [key] -> snd <$> Map.lookup key entries
  key : rest -> case Map.lookup key entries of
    Just (_, Toml.Table table) -> valueAt rest table
    _ -> Nothing

-- | The items of the array at a path. 'Nothing' when nothing is there or the
-- value is not an array.
itemsAt :: [Text] -> Table -> Maybe [Value]
itemsAt path table = case valueAt path table of
  Just (Toml.List items) -> Just items
  _ -> Nothing

-- | The string at a path. 'Nothing' when nothing is there or the value is
-- not a string.
textAt :: [Text] -> Table -> Maybe Text
textAt path table = case valueAt path table of
  Just (Toml.Text text) -> Just text
  _ -> Nothing

-- | The array of strings at a path. 'Nothing' when nothing is there, the
-- value is not an array, or one of its items is not a string.
textsAt :: [Text] -> Table -> Maybe [Text]
textsAt path table = itemsAt path table >>= traverse textOf
  where
    textOf = \case
      Toml.Text text -> Just text
      _ -> Nothing

-- | The keys of the table at a path; none when there is no table there.
keysAt :: [Text] -> Table -> [Text]
keysAt path table = case valueAt path table of
  Just (Toml.Table (MkTable entries)) -> Map.keys entries
  _ -> []

-- | The tables of the array at a path, such as each @[[package]]@ of a
-- @Cargo.lock@; none when there is no array there.
tablesAt :: [Text] -> Table -> [Table]
tablesAt path table = [entry | Toml.Table entry <- concat (itemsAt path table)]
