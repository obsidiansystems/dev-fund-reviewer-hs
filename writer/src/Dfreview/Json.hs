-- | JSON conventions shared by every record the bot writes to disk, and the
-- digests taken of them.
--
-- Records name their fields with a prefix (@checkRule@, @checkStatus@); the
-- JSON drops it (@rule@, @status@). Enumerations name their constructors in
-- CamelCase, sometimes with a prefix; the JSON is lower case with a separator.
module Dfreview.Json
  ( -- * Generic options
    recordOptions
  , emptyWhenMissing
  , enumOptions
  , enumWord

    -- * Enumerations named by a function
  , enumToJSON
  , enumParseJSON

    -- * Canonical form and digests
  , canonicalJson
  , sha256Hex
  , sha1Hex
  , digestOfJson

    -- * Reading and writing files
  , encodePretty
  , readJsonFile
  ) where

import Crypto.Hash (Digest, SHA1, SHA256, hash)
import Data.Aeson (FromJSON, Key, Options (..), ToJSON, Value (..), defaultOptions, eitherDecodeStrict', toJSON, withText)
import Data.Aeson qualified as Aeson
import Data.Aeson.Encode.Pretty qualified as Pretty
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as BL
import Data.Char (isUpper, toLower)
import Data.List (find, intersperse, sortOn)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V

-- | Options for a record whose fields all start with @prefix@:
-- @recordOptions "check"@ turns @checkRule@ into @"rule"@. A 'Nothing' field
-- is left out of the object.
recordOptions :: String -> Options
recordOptions prefix =
  defaultOptions
    { fieldLabelModifier = lowerFirst . drop (length prefix)
    , omitNothingFields = True
    }

-- | A record's JSON with an empty list for the named field when it has no
-- such field, as in a file that a build older than the field wrote.
emptyWhenMissing :: Key -> Value -> Value
emptyWhenMissing field = \case
  Object o -> Object (o <> KeyMap.singleton field (Array mempty))
  other -> other

-- | Options for an enumeration of nullary constructors, written as strings:
-- @enumOptions "Gate" '-'@ turns @GateUnknown@ into @"unknown"@, and
-- @enumOptions "" '_'@ turns @CannotVerify@ into @"cannot_verify"@.
enumOptions :: String -> Char -> Options
enumOptions prefix separator =
  defaultOptions
    { constructorTagModifier = separateWords separator . drop (length prefix)
    , allNullaryToStringTag = True
    }

-- | An enumeration written as the string a naming function gives it, for
-- names that 'enumOptions' cannot derive (such as @"da-187-monthly"@). The
-- naming function is then the only place a name is written.
enumToJSON :: (a -> Text) -> a -> Value
enumToJSON nameOf = String . nameOf

-- | Read an enumeration back from the names 'enumToJSON' writes; @what@
-- names the type in the error for an unknown string.
enumParseJSON :: (Bounded a, Enum a) => String -> (a -> Text) -> Value -> Parser a
enumParseJSON what nameOf = withText what $ \name ->
  maybe (fail ("unknown " <> what <> " " <> T.unpack name)) pure (find ((== name) . nameOf) [minBound .. maxBound])

-- | The word JSON writes for a value of an enumeration: @enumWord
-- CannotVerify@ is @"cannot_verify"@. Any other value gives its JSON text.
enumWord :: ToJSON a => a -> Text
enumWord value = case toJSON value of
  String word -> word
  other -> TE.decodeUtf8Lenient (canonicalJson other)

lowerFirst :: String -> String
lowerFirst [] = []
lowerFirst (c : cs) = toLower c : cs

-- | @separateWords '-' "MaybePrivate" == "maybe-private"@
separateWords :: Char -> String -> String
separateWords separator = go . lowerFirst
  where
    go [] = []
    go (c : cs)
      | isUpper c = separator : toLower c : go cs
      | otherwise = c : go cs

-- | A JSON text that depends only on the value: object keys in order, no
-- white space. Two jobs that hash the same value get the same digest.
canonicalJson :: Value -> ByteString
canonicalJson = BL.toStrict . Builder.toLazyByteString . build
  where
    build :: Value -> Builder
    build = \case
      Object o ->
        let member (k, v) = Builder.lazyByteString (Aeson.encode (Key.toText k)) <> ":" <> build v
         in "{" <> commaSeparated (map member (sortOn fst (KeyMap.toList o))) <> "}"
      Array a -> "[" <> commaSeparated (map build (V.toList a)) <> "]"
      scalar -> Builder.lazyByteString (Aeson.encode scalar)
    commaSeparated = mconcat . intersperse ","

-- | The sha256 of some bytes, as lower-case hex.
sha256Hex :: ByteString -> Text
sha256Hex bytes = T.pack (show (hash bytes :: Digest SHA256))

-- | The sha1 of some bytes, as lower-case hex.
sha1Hex :: ByteString -> Text
sha1Hex bytes = T.pack (show (hash bytes :: Digest SHA1))

-- | The sha256 of a value's canonical JSON.
digestOfJson :: ToJSON a => a -> Text
digestOfJson = sha256Hex . canonicalJson . toJSON

-- | Two-space indented JSON with keys in order and a final newline: the form
-- of every file in a run folder.
encodePretty :: ToJSON a => a -> ByteString
encodePretty value = BL.toStrict (Pretty.encodePretty' config value) <> "\n"
  where
    config = Pretty.defConfig{Pretty.confIndent = Pretty.Spaces 2, Pretty.confCompare = compare}

-- | A JSON file read as a value, or why it could not be.
readJsonFile :: FromJSON a => FilePath -> IO (Either Text a)
readJsonFile path = do
  bytes <- BS.readFile path
  pure $ first (\err -> T.pack path <> ": " <> T.pack err) (eitherDecodeStrict' bytes)
