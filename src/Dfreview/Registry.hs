-- | The published versions of a package, from its registry's record. The
-- name is checked before anything is read, so that a name the registry's
-- rule refuses cannot become an address of another record.
module Dfreview.Registry
  ( Published (..)
  , newestFirst
  , versionHistory
  , parseHistory
  , packagePath
  , packagePage
  , versionPage
  ) where

import Data.Aeson (Array, Object, Value (..), eitherDecodeStrict')
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.Char (isDigit)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Data.Vector qualified as V
import Dfreview.Http (Http (..), Response (..), escapedPart, httpGet)
import Dfreview.Types.Claim (Ecosystem (..), ecosystemName)

-- | One published version of a package, with when the registry recorded
-- its publication.
data Published = Published {publishedVersion :: Text, publishedAt :: UTCTime}
  deriving stock (Eq, Show)

-- | The versions by the time of their publication, the last one first.
newestFirst :: [Published] -> [Published]
newestFirst = sortOn (Down . publishedAt)

-- | A package name as its registry's address holds it, each part encoded;
-- 'Nothing' for a name no package of the registry can have.
--
-- Nothing is read for such a name: the registry reads @..@ and @%@ in an
-- address, so a name that holds either could name another package's
-- record. An npm scope keeps its @/@ joined as @%2F@.
packagePath :: Ecosystem -> Text -> Maybe Text
packagePath eco name = case eco of
  Npm -> npmPath name
  Crates -> if validCrates name then Just (escapedPart name) else Nothing
  Pypi -> if validPypi name then Just (escapedPart name) else Nothing

-- | The address part of an npm package: @@scope/name@ joins with @%2F@.
npmPath :: Text -> Maybe Text
npmPath name
  | "@" `T.isPrefixOf` name = case T.splitOn "/" (T.drop 1 name) of
      [scope, pkg]
        | validScopePart scope && validNpmPart pkg ->
            Just ("@" <> escapedPart scope <> "%2F" <> escapedPart pkg)
      _ -> Nothing
  | validNpmPart name = Just (escapedPart name)
  | otherwise = Nothing

-- | Whether a part of an npm name is one the registry takes: lowercase
-- letters, digits and @._-@, not empty.
validNpmPart :: Text -> Bool
validNpmPart part =
  not (T.null part)
    && part /= "."
    && part /= ".."
    && T.all (\c -> c >= 'a' && c <= 'z' || isDigit c || c == '.' || c == '_' || c == '-' || c == '~') part

-- | Whether a scope of an npm name is one the registry takes: the same
-- characters as a name part.
validScopePart :: Text -> Bool
validScopePart = validNpmPart

-- | Whether a crates.io name is one the registry takes: letters, digits
-- and @-@_@, starting with a letter.
validCrates :: Text -> Bool
validCrates name =
  not (T.null name)
    && maybe False (isLetter . fst) (T.uncons name)
    && T.all (\c -> c >= 'A' && c <= 'Z' || c >= 'a' && c <= 'z' || isDigit c || c == '_' || c == '-') name
  where
    isLetter c = c >= 'A' && c <= 'Z' || c >= 'a' && c <= 'z'

-- | Whether a PyPI name is one the registry takes: letters, digits and
-- @._-@, starting and ending with a letter or a digit.
validPypi :: Text -> Bool
validPypi name =
  not (T.null name)
    && startsAlnum name
    && endsAlnum name
    && T.all (\c -> c >= 'A' && c <= 'Z' || c >= 'a' && c <= 'z' || isDigit c || c == '.' || c == '_' || c == '-') name
  where
    startsAlnum text = maybe False (isAlnum . fst) (T.uncons text)
    endsAlnum text = maybe False (\(_, last') -> isAlnum last') (T.unsnoc text)
    isAlnum c = c >= 'A' && c <= 'Z' || c >= 'a' && c <= 'z' || isDigit c

-- | Every version of a package, in any order, with when it was published;
-- @Right []@ when the registry has no such package, @Left@ with why when
-- the registry could not be read or the name is not one it takes.
versionHistory :: Http -> Ecosystem -> Text -> IO (Either Text [Published])
versionHistory http eco name = case packagePath eco name of
  Nothing -> pure (Left ("`" <> name <> "` is not a name a package of " <> ecosystemName eco <> " can have"))
  Just path -> do
    answer <- httpGet http (registryUrl eco path)
    pure $ case answer of
      Left why -> Left why
      Right response
        | responseStatus response == 404 -> Right []
        | responseStatus response /= 200 ->
            Left ("the registry answered " <> T.pack (show (responseStatus response)))
        | otherwise -> parseHistory eco (responseBody response)

-- | The address of a package's record on its registry.
registryUrl :: Ecosystem -> Text -> Text
registryUrl = \case
  Npm -> \path -> "https://registry.npmjs.org/" <> path
  Crates -> \path -> "https://crates.io/api/v1/crates/" <> path
  Pypi -> \path -> "https://pypi.org/pypi/" <> path <> "/json"

-- | The address of a package's page on its registry, as a reader opens it.
packagePage :: Ecosystem -> Text -> Text
packagePage ecosystem name = case ecosystem of
  Npm -> "https://www.npmjs.com/package/" <> name
  Crates -> "https://crates.io/crates/" <> name
  Pypi -> "https://pypi.org/project/" <> name <> "/"

-- | The address of a version's page on its registry, as a reader opens it.
versionPage :: Ecosystem -> Text -> Text -> Text
versionPage ecosystem name version =
  packagePage ecosystem name <> case ecosystem of
    Npm -> "/v/" <> version
    Crates -> "/" <> version
    Pypi -> version <> "/"

-- | The published versions of a registry's answer: npm holds a @time@
-- object of every version, crates.io a list of @versions@ with a
-- @created_at@ each, PyPI a @releases@ object of every version's files,
-- whose first upload time is the publication.
parseHistory :: Ecosystem -> BS.ByteString -> Either Text [Published]
parseHistory eco bytes = case eitherDecodeStrict' bytes of
  Left err -> Left ("the registry's answer does not read as JSON: " <> T.pack err)
  Right value -> case eco of
    Npm -> npmHistory value
    Crates -> cratesHistory value
    Pypi -> pypiHistory value

-- | The published versions of an npm answer: every member of @time@ but
-- the record's own @created@ and @modified@.
npmHistory :: Value -> Either Text [Published]
npmHistory (Object o) = case lookupMember "time" o of
  Just (Object times) ->
    Right
      [ Published version at
      | (version, value) <- membersOf times
      , version /= "created" && version /= "modified"
      , Just at <- [asTime value]
      ]
  _ -> Left "the registry's answer holds no time object"
npmHistory _ = Left "the registry's answer is not an object"

-- | The published versions of a crates.io answer.
cratesHistory :: Value -> Either Text [Published]
cratesHistory (Object o) = case lookupMember "versions" o of
  Just (Array list) ->
    Right
      [ Published version at
      | (Object version_) <- toList list
      , Just (String version) <- [lookupMember "num" version_]
      , Just at <- [asTime =<< lookupMember "created_at" version_]
      ]
  _ -> Left "the registry's answer holds no versions list"
cratesHistory _ = Left "the registry's answer is not an object"

-- | The published versions of a PyPI answer: a version with no file was
-- never published, so only versions with an upload time count.
pypiHistory :: Value -> Either Text [Published]
pypiHistory (Object o) = case lookupMember "releases" o of
  Just (Object releases) ->
    Right
      [ Published version at
      | (version, files) <- membersOf releases
      , Just at <- [firstUpload files]
      ]
  _ -> Left "the registry's answer holds no releases object"
pypiHistory _ = Left "the registry's answer is not an object"

-- | The earliest upload time of a release's files.
firstUpload :: Value -> Maybe UTCTime
firstUpload (Array files) = case times of
  [] -> Nothing
  found -> Just (minimum found)
  where
    times =
      [ at
      | (Object file) <- toList files
      , Just at <- [asTime =<< lookupMember "upload_time_iso_8601" file]
      ]
firstUpload _ = Nothing

-- | The members of an object, in the order it holds them.
membersOf :: Object -> [(Text, Value)]
membersOf object = [(Key.toText k, v) | (k, v) <- KeyMap.toList object]

lookupMember :: Text -> Object -> Maybe Value
lookupMember key object = KeyMap.lookup (Key.fromText key) object

-- | The values of an array.
toList :: Array -> [Value]
toList = V.toList

-- | A time of a registry's answer: an ISO 8601 string.
asTime :: Value -> Maybe UTCTime
asTime (String text) = iso8601ParseM (T.unpack text)
asTime _ = Nothing
