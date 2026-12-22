-- | The exclusion ledger: every category of issue the teams have ever read
-- or run the bot on, with its reason and source. It is
-- @eval/exclusions.json@. An issue in any category is never drawn, and the
-- ledger only grows: what was learned from an issue stays in the bot
-- (eval/METHOD.md section 3).
module Dfreview.Eval.Ledger
  ( -- * The ledger and its categories
    LedgerEntry (..)
  , LedgerGrant (..)
  , Category (..)
  , Ledger (..)
  , readLedger

    -- * What a category excludes
  , exclusionsOf
  , excluded
  , usedOf
  , used
  , ownGrantIssues
  , teamIssues
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict', genericParseJSON, genericToJSON)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Json (recordOptions)
import GHC.Generics (Generic)

-- | One entry of a category: an issue or several, with who read or ran
-- what. The fields the other categories add ('entryTeam', 'entryWhy',
-- 'entrySource', 'entryMilestone', 'entryVia') say the same of a team's
-- list, a citation, or the milestone a number belongs to.
data LedgerEntry = LedgerEntry
  { entryIssue :: Maybe Int
  , entryIssues :: Maybe [Int]
  , entryDate :: Maybe Text
  , entryBy :: Maybe Text
  , entryWhat :: Maybe Text
  , entryTeam :: Maybe Text
  , entryWhy :: Maybe Text
  , entrySource :: Maybe Text
  , entryMilestone :: Maybe Text
  , entryVia :: Maybe [Int]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON LedgerEntry where toJSON = genericToJSON (recordOptions "entry")
instance FromJSON LedgerEntry where parseJSON = genericParseJSON (recordOptions "entry")

-- | A grant proposal file: its team, its pull request and the milestone
-- issues it is tied to.
data LedgerGrant = LedgerGrant
  { grantTeam :: Text
  , grantPr :: Maybe Int
  , grantFile :: Text
  , grantNote :: Maybe Text
  , grantIssues :: [Int]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON LedgerGrant where toJSON = genericToJSON (recordOptions "grant")
instance FromJSON LedgerGrant where parseJSON = genericParseJSON (recordOptions "grant")

-- | One category of exclusion. Only the numbers of 'categoryIssues',
-- 'categoryEntries' and 'categoryGrants' exclude; the files of
-- @repoCited@ are provenance.
data Category = Category
  { categoryReason :: Text
  , categorySource :: Maybe Text
  , categoryIssues :: Maybe [Int]
  , categoryEntries :: Maybe [LedgerEntry]
  , categoryGrants :: Maybe [LedgerGrant]
  , categoryFiles :: Maybe (Map.Map Text [Text])
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Category where toJSON = genericToJSON (recordOptions "category")
instance FromJSON Category where parseJSON = genericParseJSON (recordOptions "category")

-- | @eval/exclusions.json@. The categories are named by the method; this
-- holds whatever the file names, so a category added by a pull request
-- excludes with it.
data Ledger = Ledger
  { ledgerVersion :: Int
  , ledgerUpdated :: Text
  -- ^ The day the ledger was last grown, @2026-10-28@ for the first one.
  , ledgerMethod :: Maybe Text
  , ledgerNote :: Maybe Text
  , ledgerCategories :: Map.Map Text Category
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Ledger where toJSON = genericToJSON (recordOptions "ledger")
instance FromJSON Ledger where parseJSON = genericParseJSON (recordOptions "ledger")

-- | Read a ledger file.
readLedger :: FilePath -> IO (Either Text Ledger)
readLedger path = do
  bytes <- BS.readFile path
  pure $ case eitherDecodeStrict' bytes of
    Left err -> Left (T.pack path <> ": " <> T.pack err)
    Right ledger
      | any badNumber (allNumbers ledger) -> Left (T.pack path <> ": a negative issue number")
      | otherwise -> Right ledger
  where
    badNumber n = n < 0

-- | Every number a ledger entry names, positive and negative included.
allNumbers :: Ledger -> [Int]
allNumbers ledger =
  concatMap
    ( \c ->
        fromMaybeList (categoryIssues c)
          <> concatMap
            ( \e ->
                maybeToListOf (entryIssue e)
                  <> fromMaybeList (entryIssues e)
                  <> fromMaybeList (entryVia e)
            )
            (fromMaybeList (categoryEntries c))
          <> concatMap (fromMaybeList . Just . grantIssues) (fromMaybeList (categoryGrants c))
    )
    (Map.elems (ledgerCategories ledger))
  where
    fromMaybeList = fromMaybe []
    maybeToListOf = maybeToList

-- | The category names each number is excluded by, in the ledger's order.
exclusionsOf :: Ledger -> Map.Map Int [Text]
exclusionsOf ledger =
  Map.fromListWith
    (\a b -> a <> b)
    [ (n, [name])
    | (name, category) <- Map.toAscList (ledgerCategories ledger)
    , n <- numbersOf category
    ]
  where
    numbersOf c =
      fromMaybe [] (categoryIssues c)
        <> maybe [] (concatMap (\e -> maybeToList (entryIssue e) <> fromMaybe [] (entryIssues e))) (categoryEntries c)
        <> maybe [] (concatMap grantIssues) (categoryGrants c)

-- | Every excluded issue number, whatever the category.
excluded :: Ledger -> Set Int
excluded = Map.keysSet . exclusionsOf

-- | The category names each number is excluded by, without what a number
-- merely is: @outOfScope@ says a kind outside the pool, not that anyone
-- used the milestone, so it does not spread to the milestone's twins.
usedOf :: Ledger -> Map.Map Int [Text]
usedOf ledger = Map.filter (not . null) (fmap (filter (/= "outOfScope")) (exclusionsOf ledger))

-- | Every number a category other than @outOfScope@ excludes.
used :: Ledger -> Set Int
used = Map.keysSet . usedOf

-- | The milestones of this grant's own proposal, PR #912: their runs are
-- the delivery the Milestone 1 measurement measures, not a rehearsal.
ownGrantIssues :: Ledger -> Set Int
ownGrantIssues ledger =
  Set.fromList
    [ n
    | g <- concatMap (fromMaybe [] . categoryGrants) (Map.elems (ledgerCategories ledger))
    , grantPr g == Just 912
    , n <- grantIssues g
    ]

-- | The two teams' own milestones: those of FTP's and Obsidian's grants,
-- and those a team member is named on or gave user feedback on
-- (@teamAffiliated@). Apart from this grant's own, they count toward no
-- measurement.
teamIssues :: Ledger -> Set Int
teamIssues = Map.keysSet . Map.filter (any ofTeams) . exclusionsOf
  where
    ofTeams category = category == "team" || category == "teamAffiliated"
