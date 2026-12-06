-- | The YAML formats of the three Fund-side lists (their examples are in
-- @fund/@), as records Aeson reads: one entry per reviewer, one per grant,
-- and the tagging list. The checks that a wrong file is refused live in
-- "Dfreview.People", which builds the types the bot holds.
module Dfreview.People.Lists
  ( Entry (..)
  , TeamFlag (..)
  , RoleTag (..)
  , TagEntry (..)
  , Topic (..)
  , ReviewersFile (..)
  , TaggingFile (..)
  , GrantEntry (..)
  , GranteesFile (..)
  ) where

import Data.Aeson (FromJSON (..), Value, parseJSON, withObject, withText, (.!=), (.:), (.:?))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseEither)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import GHC.Generics (Generic)

-- | One reviewer entry of reviewers.yml. The @why@ and @vote@ words the
-- examples carry are for people, not for the bot, so they are not read.
data Entry = Entry
  { entryLogin :: Text
  , entryOrg :: Maybe Text
  , entryTeam :: Maybe TeamFlag
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON Entry where
  parseJSON = withObject "reviewer entry" $ \o -> do
    login <- o .: "login"
    org <- o .:? "org"
    team <- o .:? "team"
    pure Entry{entryLogin = login, entryOrg = org, entryTeam = team}

-- | Which team an entry names.
data TeamFlag = FlagFtp | FlagObsidian
  deriving stock (Eq, Ord, Show, Enum, Bounded)

instance FromJSON TeamFlag where
  parseJSON = withText "team" (maybe (fail "expected team ftp or obsidian") pure . teamOfText)

-- | @ftp@ or @obsidian@, as reviewers.yml writes it.
teamOfText :: Text -> Maybe TeamFlag
teamOfText = \case
  "ftp" -> Just FlagFtp
  "obsidian" -> Just FlagObsidian
  _ -> Nothing

-- | A role group of reviewers.yml: the object key the entries stand under.
data RoleTag = RoleSig | RoleFoundation | RoleDigitalAsset | RoleCommittee
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The reviewers.yml file, with the teams, the role groups and the
-- excluded logins.
data ReviewersFile = ReviewersFile
  { reviewersIncludeSig :: Maybe Text
  , reviewersTeams :: Map TeamFlag [Text]
  , reviewersEntries :: [(RoleTag, Entry)]
  , reviewersExclude :: [Text]
  }
  deriving stock (Eq, Show)

instance FromJSON ReviewersFile where
  parseJSON = withObject "reviewers.yml" $ \o -> do
    include <- o .:? "include"
    includeSig <- case include :: Maybe Value of
      Nothing -> pure Nothing
      Just iv -> withObject "include" (.: "sig_directory") iv
    teams <- o .:? "teams"
    teamLists <- case teams of
      Nothing -> pure (Map.fromList [(FlagFtp, []), (FlagObsidian, [])])
      Just t -> do
        ftp <- t .:? "ftp" .!= []
        obsidian <- t .:? "obsidian" .!= []
        pure (Map.fromList [(FlagFtp, ftp), (FlagObsidian, obsidian)])
    reviewers <- o .:? "reviewers"
    entries <- case reviewers :: Maybe Value of
      Nothing -> pure []
      Just rvs -> withObject "reviewer groups" (\g -> entriesOf g) rvs
    exclude <- o .:? "exclude" .!= []
    pure
      ReviewersFile
        { reviewersIncludeSig = includeSig
        , reviewersTeams = teamLists
        , reviewersEntries = entries
        , reviewersExclude = exclude
        }

-- | A @login, why@ entry of tagging.yml.
data TagEntry = TagEntry
  { tagEntryLogin :: Text
  , tagEntryWhy :: Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON TagEntry where
  parseJSON = withObject "tag entry" $ \o -> do
    login <- o .: "login"
    why <- o .:? "why" .!= ""
    pure TagEntry{tagEntryLogin = login, tagEntryWhy = why}

-- | One topic of tagging.yml: a match pattern and the logins it tags.
data Topic = Topic
  { topicKey :: Text
  , topicMatch :: Text
  , topicTags :: [TagEntry]
  }
  deriving stock (Eq, Show)

-- | The tagging.yml file.
data TaggingFile = TaggingFile
  { taggingMaxTags :: Int
  , taggingAreas :: Map Text [TagEntry]
  , taggingTopics :: [Topic]
  , taggingNever :: [Text]
  }
  deriving stock (Eq, Show)

instance FromJSON TaggingFile where
  parseJSON = withObject "tagging.yml" $ \o -> do
    maxTags <- o .:? "max_tags" .!= 3
    areas <- o .:? "areas"
    areaLists <- case areas of
      Nothing -> pure mempty
      Just a -> withObject "areas" (\g -> Map.fromList <$> mapM (\(k, v) -> (Key.toText k,) <$> parseJSON v) (KeyMap.toList g)) a
    topics <- o .:? "topics"
    topicList <- case topics of
      Nothing -> pure []
      Just (tv :: Value) -> withObject "topics" (pure . topicsOf) tv
    never <- o .:? "never" .!= []
    pure TaggingFile{taggingMaxTags = maxTags, taggingAreas = areaLists, taggingTopics = topicList, taggingNever = never}

-- | The four role groups of reviewers.yml, in the order the file names them.
entriesOf :: KeyMap.KeyMap Value -> Parser [(RoleTag, Entry)]
entriesOf g =
  fmap concat . traverse readRole $
    [(RoleSig, "sig"), (RoleFoundation, "foundation"), (RoleDigitalAsset, "digital-asset"), (RoleCommittee, "committee")]
  where
    readRole (role, key) = do
      entries <- g .:? key
      pure (maybe [] (map (role,)) (entries :: Maybe [Entry]))

-- | One entry per key of the topics object.
topicsOf :: KeyMap.KeyMap Value -> [Topic]
topicsOf topics =
  [ Topic{topicKey = Key.toText k, topicMatch = match, topicTags = tags}
  | (k, v) <- KeyMap.toList topics
  , (match, tags) <- maybeToList (readTopic v)
  ]
  where
    readTopic = previewObject (\t -> (,) <$> t .: "match" <*> t .: "tags")

-- | Reads an object value with @f@, or nothing when it is not an object.
previewObject :: (KeyMap.KeyMap Value -> Parser a) -> Value -> Maybe a
previewObject f = either (const Nothing) Just . parseEither (withObject "topic" f)

-- | The grantees.yml file.
data GranteesFile = GranteesFile
  { granteesGrants :: [GrantEntry]
  }
  deriving stock (Eq, Show)

instance FromJSON GranteesFile where
  parseJSON = withObject "grantees.yml" $ \o -> GranteesFile <$> o .:? "grants" .!= []

-- | One grant of grantees.yml: the proposal PR it is for, the extra
-- grantee logins and the grant's organizations for the conflict rule.
data GrantEntry = GrantEntry
  { grantEntryPr :: Int
  , grantEntryLogins :: [Text]
  , grantEntryOrgs :: [Text]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON GrantEntry where
  parseJSON = withObject "grant" $ \o -> do
    pr <- o .: "pr"
    logins <- o .: "logins"
    orgs <- o .:? "orgs" .!= []
    pure GrantEntry{grantEntryPr = pr, grantEntryLogins = logins, grantEntryOrgs = orgs}
