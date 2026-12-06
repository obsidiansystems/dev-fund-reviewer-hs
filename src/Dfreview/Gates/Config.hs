-- | The committee's gate list: @config/gates.yml@, which names the gates to
-- run, in their order, with each gate's settings written beside it.
--
-- The committee edits the list by pull request. The gate script reads it
-- before any model call: a gate that is not on the list does not run, and a
-- gate the bot does not know reports unknown instead of an error. This
-- module parses the file and holds the small readers the gate settings are
-- written with; each gate's own settings are checked by that gate's module.
module Dfreview.Gates.Config
  ( -- * The list and its entries
    GateEntry (..)
  , GateList (..)
  , parseGateList

    -- * The gates the bot knows
  , knownGateIds
  , knownGateTitle

    -- * Readers for gate settings
  , entryKeys
  , textAt
  , textListAt
  , textMapAt
  , intAt
  , boolAt
  , levelOfText
  ) where

import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (first)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Vector qualified as Vector
import Data.Yaml (decodeEither')
import Dfreview.Types.Gate (Level (..))

-- | One entry of the gate list: which gate runs, under what title, and its
-- settings as the file wrote them. Each gate's module reads its settings.
data GateEntry = GateEntry
  { gateEntryId :: Text
  , gateEntryTitle :: Maybe Text
  , gateEntrySettings :: Value
  -- ^ The whole entry, so that a gate reads the keys written beside its id.
  }
  deriving (Eq, Show)

-- | The gate list as @config/gates.yml@ holds it.
data GateList = GateList
  { gateListVersion :: Int
  , gateListDraft :: Bool
  -- ^ True while the committee has not confirmed the list.
  , gateListGates :: [GateEntry]
  -- ^ In the order of the file: the gate script runs them in this order.
  }
  deriving (Eq, Show)

-- | The gates this bot can run, in the order they are documented.
knownGateIds :: [Text]
knownGateIds = ["champion-endorsement", "open-vote", "unmerged-dependencies"]

-- | The title a gate is shown under when its entry names none.
knownGateTitle :: Text -> Text
knownGateTitle = \case
  "champion-endorsement" -> "Champion's endorsement of this delivery"
  "open-vote" -> "GitVote vote on this milestone"
  "unmerged-dependencies" -> "Unmerged or unaccepted dependencies"
  other -> other

-- | Parse the gate list. A file that is not YAML of the right shape says why.
parseGateList :: Text -> Either Text GateList
parseGateList text = do
  value <- first (\e -> "not valid YAML: " <> T.pack (firstLine (show e))) (decodeEither' (encodeUtf8 text))
  keys <- entryKeys value
  version <- intAt "version" keys >>= maybe (Left "the key version is missing") Right
  if version /= 1
    then Left ("version is " <> T.pack (show version) <> ", not 1")
    else do
      draft <- fromMaybe False <$> boolAt "draft" keys
      gatesValue <- maybe (Left "the key gates is missing") Right (KeyMap.lookup (Key.fromText "gates") keys)
      gates <- asArray "gates" gatesValue
      entries <- mapM entryOf gates
      pure GateList{gateListVersion = version, gateListDraft = draft, gateListGates = entries}
  where
    entryOf gate = do
      keys <- entryKeys gate
      ident <- textAt "id" keys >>= maybe (Left "an entry has no id") Right
      if T.null ident
        then Left "an entry has an empty id"
        else do
          title <- textAt "title" keys
          pure GateEntry{gateEntryId = ident, gateEntryTitle = title, gateEntrySettings = gate}

-- | The keys of a mapping, or why the value is not one.
entryKeys :: Value -> Either Text (KeyMap Value)
entryKeys = \case
  Object keys -> Right keys
  _ -> Left "it is not a mapping"

-- | One text setting: 'Nothing' when the key is absent, and why when it
-- holds something else.
textAt :: Text -> KeyMap Value -> Either Text (Maybe Text)
textAt name keys = case KeyMap.lookup (Key.fromText name) keys of
  Nothing -> Right Nothing
  Just (String t) -> Right (Just t)
  Just _ -> Left ("the setting " <> name <> " is not text")

-- | One setting that is a list of texts.
textListAt :: Text -> KeyMap Value -> Either Text (Maybe [Text])
textListAt name keys = case KeyMap.lookup (Key.fromText name) keys of
  Nothing -> Right Nothing
  Just value -> do
    items <- asArray name value
    Just <$> mapM (asText ("an entry of " <> name)) items

-- | One setting that maps names to texts, such as the vote labels.
textMapAt :: Text -> KeyMap Value -> Either Text (Maybe (Map Text Text))
textMapAt name keys = case KeyMap.lookup (Key.fromText name) keys of
  Nothing -> Right Nothing
  Just value -> do
    inner <- entryKeys value
    Just . Map.fromList <$> mapM (\(k, v) -> (Key.toText k,) <$> asText ("the setting " <> name) v) (KeyMap.toList inner)

-- | One whole-number setting.
intAt :: Text -> KeyMap Value -> Either Text (Maybe Int)
intAt name keys = case KeyMap.lookup (Key.fromText name) keys of
  Nothing -> Right Nothing
  Just (Number n) -> Right (Just (round n))
  Just _ -> Left ("the setting " <> name <> " is not a whole number")

-- | One yes-or-no setting.
boolAt :: Text -> KeyMap Value -> Either Text (Maybe Bool)
boolAt name keys = case KeyMap.lookup (Key.fromText name) keys of
  Nothing -> Right Nothing
  Just (Bool b) -> Right (Just b)
  Just _ -> Left ("the setting " <> name <> " is not true or false")

-- | @levelOfText "flag" == GateFlag@: the level a gate setting names.
levelOfText :: Text -> Either Text Level
levelOfText word = case T.toLower (T.strip word) of
  "pass" -> Right GatePass
  "flag" -> Right GateFlag
  "unknown" -> Right GateUnknown
  other -> Left ("\"" <> other <> "\" is not a level: the levels are pass, flag and unknown")

asText :: Text -> Value -> Either Text Text
asText what = \case
  String t -> Right t
  _ -> Left (what <> " is not text")

asArray :: Text -> Value -> Either Text [Value]
asArray what = \case
  Array items -> Right (Vector.toList items)
  _ -> Left (what <> " is not a list")

firstLine :: String -> String
firstLine = takeWhile (/= '\n')
