-- | The exclusion ledger: every category of issue the teams have ever read
-- or run the bot on, with its reason and source. It is
-- @eval/exclusions.json@. An issue in any category is never drawn, and the
-- ledger only grows: what was learned from an issue stays in the bot
-- (eval/METHOD.md section 2).
module Dfreview.Eval.Ledger
  ( -- * The ledger and its categories
    LedgerEntry (..)
  , LedgerGrant (..)
  , Category (..)
  , Ledger (..)
  , readLedger
  , decodeLedger

    -- * The numbers an entry or a category names
  , ledgerEntries
  , entryIssueNumbers
  , categoryIssueNumbers

    -- * What a category excludes
  , outOfScopeCategory
  , teamCategory
  , thisGrantPr
  , exclusionReasons
  , excludedIssues
  , usedIssues
  , ownGrantIssues
  , teamIssues
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict', genericParseJSON, genericToJSON)
import Data.ByteString qualified as BS
import Data.Foldable (fold)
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

-- | Read a ledger file, refusing one that names a negative issue number.
readLedger :: FilePath -> IO (Either Text Ledger)
readLedger path = decodeLedger path <$> BS.readFile path

-- | 'readLedger' without the read: the bytes of a ledger file, and the path
-- its errors name. A @0@ is accepted: @repoCited@ lists one.
decodeLedger :: FilePath -> BS.ByteString -> Either Text Ledger
decodeLedger path bytes = case eitherDecodeStrict' bytes of
  Left err -> Left (T.pack path <> ": " <> T.pack err)
  Right ledger -> case filter (< 0) (allNumbers ledger) of
    [] -> Right ledger
    negatives -> Left (T.pack path <> ": " <> T.intercalate "; " [T.pack (show n) <> ": not an issue number" | n <- negatives])

-- | Every entry of every category, in the categories' order.
ledgerEntries :: Ledger -> [LedgerEntry]
ledgerEntries = concatMap (fold . categoryEntries) . Map.elems . ledgerCategories

-- | The issues an entry excludes: its @issue@ and its @issues@. Its @via@
-- only points at twins, and excludes nothing.
entryIssueNumbers :: LedgerEntry -> [Int]
entryIssueNumbers e = maybeToList (entryIssue e) <> fold (entryIssues e)

-- | The issues a category excludes: its own list, its entries' and its
-- grants'. The files of @repoCited@ are provenance and exclude nothing.
categoryIssueNumbers :: Category -> [Int]
categoryIssueNumbers c =
  fold (categoryIssues c)
    <> foldMap (concatMap entryIssueNumbers) (categoryEntries c)
    <> foldMap (concatMap grantIssues) (categoryGrants c)

-- | Every number a ledger names, the excluding ones and every @via@: what
-- 'decodeLedger' checks.
allNumbers :: Ledger -> [Int]
allNumbers ledger =
  concat
    [ categoryIssueNumbers c <> foldMap (concatMap (fold . entryVia)) (categoryEntries c)
    | c <- Map.elems (ledgerCategories ledger)
    ]

-- | The category that says only what an issue is (a kind outside the pool),
-- not that anyone used it.
outOfScopeCategory :: Text
outOfScopeCategory = "outOfScope"

-- | The category of the two teams' own grants.
teamCategory :: Text
teamCategory = "team"

-- | The category of the milestones a team member is named on or gave user
-- feedback on.
teamAffiliatedCategory :: Text
teamAffiliatedCategory = "teamAffiliated"

-- | This grant's own proposal pull request.
thisGrantPr :: Int
thisGrantPr = 912

-- | The category names each number is excluded by, in the categories'
-- alphabetical order (the ledger's map order).
exclusionReasons :: Ledger -> Map.Map Int [Text]
exclusionReasons ledger =
  Map.fromListWith
    (flip (<>))
    [ (n, [name])
    | (name, category) <- Map.toAscList (ledgerCategories ledger)
    , n <- categoryIssueNumbers category
    ]

-- | Every excluded issue number, whatever the category.
excludedIssues :: Ledger -> Set Int
excludedIssues = Map.keysSet . exclusionReasons

-- | Every number a category other than 'outOfScopeCategory' excludes: what
-- the teams used. A kind outside the pool says what an issue is, not that
-- anyone used the milestone, so it does not spread to the milestone's twins.
usedIssues :: Ledger -> Set Int
usedIssues = Map.keysSet . Map.filter (any (/= outOfScopeCategory)) . exclusionReasons

-- | The milestones of this grant's own proposal ('thisGrantPr'): their runs
-- are the delivery the Milestone 1 measurement measures, not a rehearsal.
ownGrantIssues :: Ledger -> Set Int
ownGrantIssues ledger =
  Set.fromList
    [ n
    | g <- concatMap (fromMaybe [] . categoryGrants) (Map.elems (ledgerCategories ledger))
    , grantPr g == Just thisGrantPr
    , n <- grantIssues g
    ]

-- | The two teams' own milestones: those of FTP's and Obsidian's grants
-- ('teamCategory') and those a team member is named on or gave user
-- feedback on ('teamAffiliatedCategory'). Apart from this grant's own, they
-- count toward no measurement.
teamIssues :: Ledger -> Set Int
teamIssues = Map.keysSet . Map.filter (any (`elem` [teamCategory, teamAffiliatedCategory])) . exclusionReasons
