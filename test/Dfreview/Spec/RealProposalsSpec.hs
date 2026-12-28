-- | The criteria of milestones, compared with expected readings that are
-- kept as fixtures. The fields of a proposal's header are read from the
-- same texts.
--
-- Each named file of @test\/fixtures\/proposals\/@ holds a proposal with
-- the criteria expected of each of its milestones, or an issue body with
-- the criteria expected of it. The two @cases-@ files hold many short
-- texts of the same two shapes, each written to try one wording or one
-- layout. The folder's README says where the texts and the expected
-- criteria come from.
--
-- @differences.json@ lists the cases that this reader is known to read
-- differently, in groups with a reason each. A listed case is shown as
-- pending with its reason. It fails once the reader agrees with the
-- fixture, so that the list cannot name a difference that is gone.
module Dfreview.Spec.RealProposalsSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (FromJSON (..), eitherDecodeFileStrict', withObject, (.!=), (.:), (.:?))
import Data.Either (fromRight)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown (plain)
import Dfreview.Spec.Find (findSection)
import Dfreview.Spec.Milestone (Reading (..), bodyReading, milestoneReading, readingCriteria)
import Dfreview.Spec.Page (pageOf)
import Dfreview.Spec.Proposal.File (championLines, organizationLine)
import Dfreview.Spec.Sections (layoutOf)
import Dfreview.Spec.Title (milestoneOf)
import Dfreview.Types.Milestone (Criterion (..), CriterionKind (..))
import Test.Hspec

-- | One fixture: a text, and what is expected of its milestones when it
-- is a proposal, or of the whole of it when it is an issue body.
data Fixture = Fixture
  { fixtureName :: Maybe Text
  -- ^ The name of a case in a file of many; a file of one has none.
  , fixtureText :: Text
  , fixtureMilestones :: [Milestone]
  , fixtureBody :: Maybe Body
  }

-- | One milestone of a proposal.
data Milestone = Milestone
  { milestoneNumber :: Text
  , milestoneTitle :: Text
  -- ^ The milestone's name, as the issue of its delivery would carry it.
  , milestoneFound :: Bool
  -- ^ Whether the proposal ties a section to this milestone.
  , milestoneItems :: [Item]
  -- ^ The criteria it is judged by, in order.
  , milestoneNotJudged :: Int
  -- ^ How many proposal-wide criteria are set for another milestone or
  -- for the whole grant.
  , milestoneProcess :: Int
  -- ^ How many proposal-wide sentences say how the Fund decides.
  }

-- | The criteria of an issue body.
newtype Body = Body
  { bodyItems :: [Item]
  }

-- | One criterion: its id, its kind, its line and its text.
data Item = Item
  { itemId :: Text
  , itemKind :: CriterionKind
  , itemLine :: Int
  , itemText :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON Fixture where
  parseJSON = withObject "fixture" $ \o -> do
    name <- o .:? "name"
    text <- o .: "text"
    milestones <- o .:? "milestones" .!= []
    body <- o .:? "body"
    pure Fixture{fixtureName = name, fixtureText = text, fixtureMilestones = milestones, fixtureBody = body}

instance FromJSON Milestone where
  parseJSON = withObject "milestone" $ \o -> do
    number <- o .: "milestone"
    title <- o .:? "title" .!= ""
    found <- o .: "found"
    items <- o .:? "items" .!= []
    notJudged <- o .:? "notJudged" .!= ([] :: [Unread])
    process <- o .:? "process" .!= ([] :: [Unread])
    pure
      Milestone
        { milestoneNumber = number
        , milestoneTitle = title
        , milestoneFound = found
        , milestoneItems = items
        , milestoneNotJudged = length notJudged
        , milestoneProcess = length process
        }

instance FromJSON Body where
  parseJSON = withObject "body" $ \o -> Body <$> o .: "items"

instance FromJSON Item where
  parseJSON = withObject "item" $ \o -> do
    ident <- o .: "id"
    kind <- o .: "kind"
    line <- o .: "line"
    text <- o .: "text"
    pure Item{itemId = ident, itemKind = kind, itemLine = line, itemText = text}

-- | An entry of a list that is only counted.
data Unread = Unread

instance FromJSON Unread where
  parseJSON _ = pure Unread

itemOf :: Criterion -> Item
itemOf criterion =
  Item
    { itemId = criterionId criterion
    , itemKind = criterionKind criterion
    , itemLine = criterionLine criterion
    , itemText = criterionText criterion
    }

-- | What is compared of a criterion: its id, its kind, its line and its
-- words. The marks of inline code and emphasis are left out, since a
-- fixture may hold them or not.
shown :: Item -> (Text, CriterionKind, Int, Text)
shown item = (itemId item, itemKind item, itemLine item, wordsOf (itemText item))
  where
    wordsOf = T.unwords . T.words . T.filter (`notElem` ("`*_\\" :: String))

-- | What a reader makes of one milestone, as far as it is compared.
data Compared = Compared
  { comparedFound :: Bool
  -- ^ Whether the proposal ties a section to this milestone.
  , comparedItems :: [(Text, CriterionKind, Int, Text)]
  -- ^ The criteria the milestone is judged by, in order.
  , comparedNotJudged :: Int
  -- ^ How many proposal-wide criteria it is not judged by.
  , comparedProcess :: Int
  -- ^ How many proposal-wide sentences say how the Fund decides.
  }
  deriving stock (Eq, Show)

-- | A group of cases that this reader reads differently, and why.
data Difference = Difference
  { differenceReason :: Text
  , differenceCases :: [Text]
  -- ^ A case's name, then a slash and the milestone when it is a proposal.
  }

instance FromJSON Difference where
  parseJSON = withObject "difference" $ \o -> do
    reason <- o .: "reason"
    cases <- o .: "cases"
    pure Difference{differenceReason = reason, differenceCases = cases}

-- | The fixtures of one text each: proposals first, then issue bodies.
names :: [String]
names =
  [ "nodejumper-rust-sdk"
  , "unlockit-concordia"
  , "x402-protocol-integration"
  , "bitsafe-decentralization-manager"
  , "dev-fund-reviewer"
  , "dev-fund-reviewer-earlier"
  , "two-milestones"
  , "body-go-sdk-milestone-4"
  , "body-dex-reference-milestone-3"
  ]

-- | The files that hold a list of short cases.
caseFiles :: [String]
caseFiles = ["cases-proposals", "cases-bodies"]

fixturePath :: String -> FilePath
fixturePath name = "test/fixtures/proposals/" <> name <> ".json"

-- | The text of a fixture of one proposal.
proposalOf :: String -> IO Text
proposalOf name = either fail (pure . fixtureText) =<< eitherDecodeFileStrict' (fixturePath name)

spec :: Spec
spec = do
  listed <- runIO (eitherDecodeFileStrict' (fixturePath "differences"))
  let known = Map.fromList [(name, differenceReason d) | d <- fromRight [] listed, name <- differenceCases d]
  it "has a readable list of differences" (either expectationFailure (const (pure ())) listed)
  describe "the criteria of real milestones" $
    forM_ names $ \name -> do
      loaded <- runIO (eitherDecodeFileStrict' (fixturePath name))
      describe name $ case loaded of
        Left problem -> it "is a readable fixture" (expectationFailure problem)
        Right fixture -> fixtureSpec known (T.pack name) fixture
  describe "the criteria of short cases" $
    forM_ caseFiles $ \file -> do
      loaded <- runIO (eitherDecodeFileStrict' (fixturePath file))
      describe file $ case loaded of
        Left problem -> it "is a readable fixture" (expectationFailure problem)
        Right fixtures -> forM_ (fixtures :: [Fixture]) $ \fixture -> do
          let name = fromMaybe "unnamed" (fixtureName fixture)
          describe (T.unpack name) (fixtureSpec known name fixture)
  describe "the header of real proposals" $ do
    it "reads the champion from its own line alone where ten labels share one paragraph" $ do
      text <- proposalOf "dev-fund-reviewer"
      [champion] <- pure [plain line | Just line <- map (T.stripPrefix "**Champion:** ") (T.lines text)]
      championLines text `shouldBe` [champion]
    it "reads the organization in a table row Org and on its own line of a paragraph" $ do
      organizations <- mapM (fmap organizationLine . proposalOf) ["nodejumper-rust-sdk", "unlockit-concordia", "x402-protocol-integration", "bitsafe-decentralization-manager", "dev-fund-reviewer"]
      organizations `shouldBe` map Just ["NODEJUMPER", "Unlockit", "FTP", "BitSafe", "Obsidian Systems and FTP"]

-- | One example for each milestone of a proposal, or one for an issue body.
fixtureSpec :: Map Text Text -> Text -> Fixture -> Spec
fixtureSpec known name fixture = do
  forM_ (fixtureMilestones fixture) $ \milestone ->
    it ("Milestone " <> T.unpack (milestoneNumber milestone)) $
      agrees known (name <> "/" <> milestoneNumber milestone) (readingOf milestone) (expected milestone)
  forM_ (fixtureBody fixture) $ \body ->
    it "the body" $
      agrees known name (map (shown . itemOf) (readingCriteria (bodyReading page))) (map shown (bodyItems body))
  where
    page = pageOf (fixtureText fixture)
    layout = layoutOf page
    -- the section is looked for as an issue titled "Milestone N: name" would look for it
    wanted milestone = milestoneOf ("Milestone " <> milestoneNumber milestone <> ": " <> milestoneTitle milestone)
    readingOf milestone = case findSection page layout (wanted milestone) of
      Nothing -> Compared{comparedFound = False, comparedItems = [], comparedNotJudged = 0, comparedProcess = 0}
      Just found ->
        let reading = milestoneReading page layout found
         in Compared
              { comparedFound = True
              , comparedItems = map (shown . itemOf) (readingCriteria reading)
              , comparedNotJudged = length (readingNotJudged reading)
              , comparedProcess = length (readingProcess reading)
              }
    expected milestone =
      Compared
        { comparedFound = milestoneFound milestone
        , comparedItems = map shown (milestoneItems milestone)
        , comparedNotJudged = milestoneNotJudged milestone
        , comparedProcess = milestoneProcess milestone
        }

-- | A reading agrees with the fixture, unless the case is a listed
-- difference. A listed case is pending while it differs, and fails when
-- it does not.
agrees :: (Eq a, Show a) => Map Text Text -> Text -> a -> a -> Expectation
agrees known name actual expected = case Map.lookup name known of
  Nothing -> actual `shouldBe` expected
  Just reason
    | actual == expected ->
        expectationFailure (T.unpack name <> " agrees with its fixture now: take it out of differences.json")
    | otherwise -> pendingWith (T.unpack reason)
