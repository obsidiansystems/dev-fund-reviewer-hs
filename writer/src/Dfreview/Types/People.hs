-- | Who is who on a milestone issue. The lists live in the Fund's
-- repository, under @.github/dev-fund-reviewer/@, and change by pull request.
module Dfreview.Types.People
  ( Role (..)
  , Team (..)
  , Person (..)
  , People (..)
  , TagRule (..)
  , Tagging (..)
  , noTagging
  , Grant (..)
  , FundLists (..)
  , ListsSource (..)
  , describeListsSource
  , listsFile
  , Capacity (..)
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Json (enumOptions, recordOptions)
import GHC.Generics (Generic)

-- | Why someone is a listed reviewer.
data Role = Sig | Foundation | DigitalAsset | Committee
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Role where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON Role where parseJSON = genericParseJSON (enumOptions "" '-')

-- | The two teams that build the bot. Their staff may start runs, but their
-- runs and marks count toward no measurement.
data Team = Ftp | Obsidian
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Team where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON Team where parseJSON = genericParseJSON (enumOptions "" '-')

-- | A listed reviewer.
data Person = Person
  { personLogin :: Text
  , personName :: Maybe Text
  -- ^ The name the SIG directory gives, which a proposal's Champion line
  -- may use in place of a login.
  , personRoles :: [Role]
  , personOrgs :: [Text]
  , personTeam :: Maybe Team
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Person where toJSON = genericToJSON (recordOptions "person")
instance FromJSON Person where parseJSON = genericParseJSON (recordOptions "person")

-- | The listed reviewers, by login in lower case.
newtype People = People {peopleByLogin :: Map Text Person}
  deriving stock (Eq, Show, Generic)
  deriving newtype (ToJSON, FromJSON)

-- | Whom to tag when a heads-up matches a pattern.
data TagRule = TagRule
  { tagRuleMatch :: Text
  -- ^ A regular expression, matched without case against the criterion.
  , tagRuleLogins :: [Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON TagRule where toJSON = genericToJSON (recordOptions "tagRule")
instance FromJSON TagRule where parseJSON = genericParseJSON (recordOptions "tagRule")

-- | The tagging list: the only people, besides the milestone's champion,
-- whom the bot may tag.
data Tagging = Tagging
  { taggingMaxTags :: Int
  -- ^ At most three.
  , taggingAreas :: Map Text [Text]
  -- ^ By SIG area of the proposal: the logins to tag for it.
  , taggingTopics :: [TagRule]
  , taggingNever :: [Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Tagging where toJSON = genericToJSON (recordOptions "tagging")
instance FromJSON Tagging where parseJSON = genericParseJSON (recordOptions "tagging")

-- | The tagging settings when the Fund lists none: at most three tags.
noTagging :: Tagging
noTagging = Tagging{taggingMaxTags = 3, taggingAreas = mempty, taggingTopics = [], taggingNever = []}

-- | Extra grantee logins and organizations for one grant, by its proposal PR.
data Grant = Grant
  { grantPr :: Int
  , grantLogins :: [Text]
  , grantOrgs :: [Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Grant where toJSON = genericToJSON (recordOptions "grant")
instance FromJSON Grant where parseJSON = genericParseJSON (recordOptions "grant")

-- | Where a run's lists came from. The roster decides who exists, so a
-- reader of a verdict is owed the answer, and the bot's own examples are
-- read only when someone asks for them.
data ListsSource
  = -- | The Fund's repository, under @.github/dev-fund-reviewer/@ on its
    -- default branch.
    ListsFund
  | -- | The bot's own example lists, from this path of its repository.
    ListsExamples FilePath
  deriving stock (Eq, Show, Generic)

-- | Where a list was read from, in the words a report shows: a gate that
-- names people has to say whose list it was working from.
describeListsSource :: ListsSource -> Text
describeListsSource source = case source of
  ListsFund -> "the Fund's repository"
  ListsExamples file -> "the bot's own example list " <> T.pack file

-- | The path of one list in the repository it is read from: the Fund's, under
-- @.github/dev-fund-reviewer/@, or the bot's own examples under @fund/@.
listsFile :: Bool -> Text -> FilePath
listsFile example name
  | example = "fund/" <> T.unpack name <> ".example.yml"
  | otherwise = ".github/dev-fund-reviewer/" <> T.unpack name <> ".yml"

-- | The three Fund-side lists together, and where they were read from.
data FundLists = FundLists
  { listsPeople :: People
  , listsTagging :: Tagging
  , listsGrants :: [Grant]
  , listsSource :: ListsSource
  }
  deriving stock (Eq, Show, Generic)

-- | What a login is on one milestone issue. Someone who is both a listed
-- reviewer and from the grantee's organization stands as the grantee there.
data Capacity = AsGrantee | AsReviewer | AsOther
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
