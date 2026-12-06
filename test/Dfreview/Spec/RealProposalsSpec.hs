-- | The criteria of real milestones, read from proposals as the Fund's
-- repository holds them.
--
-- Each file of @test\/fixtures\/proposals\/@ holds a proposal with the
-- criteria expected of each of its milestones, or an issue body with the
-- criteria expected of it. The folder's README says where the texts and
-- the expected criteria come from.
module Dfreview.Spec.RealProposalsSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (FromJSON (..), eitherDecodeFileStrict', withObject, (.!=), (.:), (.:?))
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Spec (issueCriteria, proposalCriteria)
import Dfreview.Spec.Scope (Scoped (..))
import Dfreview.Spec.Sections (findSection, milestoneSections)
import Dfreview.Types.Milestone (Criterion (..), CriterionKind (..))
import Test.Hspec

-- | One fixture: a text, and what is expected of its milestones when it
-- is a proposal, or of the whole of it when it is an issue body.
data Fixture = Fixture
  { fixtureText :: Text
  , fixtureMilestones :: [Milestone]
  , fixtureBody :: Maybe Body
  }

-- | One milestone of a proposal.
data Milestone = Milestone
  { milestoneNumber :: Text
  , milestoneFound :: Bool
  -- ^ Whether the proposal has a section that is this milestone's alone.
  , milestoneItems :: [Item]
  -- ^ The criteria it is judged by, in order.
  , milestoneNotJudged :: Int
  -- ^ How many proposal-wide criteria are set for another milestone or
  -- for the whole grant.
  , milestoneProcess :: Int
  -- ^ How many proposal-wide sentences say how the Fund decides.
  }

-- | An issue body's milestone and its criteria.
data Body = Body
  { bodyMilestone :: Text
  , bodyItems :: [Item]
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
    text <- o .: "text"
    milestones <- o .:? "milestones" .!= []
    body <- o .:? "body"
    pure Fixture{fixtureText = text, fixtureMilestones = milestones, fixtureBody = body}

instance FromJSON Milestone where
  parseJSON = withObject "milestone" $ \o -> do
    number <- o .: "milestone"
    found <- o .: "found"
    items <- o .:? "items" .!= []
    notJudged <- o .:? "notJudged" .!= ([] :: [Unread])
    process <- o .:? "process" .!= ([] :: [Unread])
    pure
      Milestone
        { milestoneNumber = number
        , milestoneFound = found
        , milestoneItems = items
        , milestoneNotJudged = length notJudged
        , milestoneProcess = length process
        }

instance FromJSON Body where
  parseJSON = withObject "body" $ \o -> do
    milestone <- o .: "milestone"
    items <- o .: "items"
    pure Body{bodyMilestone = milestone, bodyItems = items}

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

-- | The fixtures: proposals first, then issue bodies.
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

spec :: Spec
spec = describe "the criteria of real milestones" $
  forM_ names $ \name -> do
    loaded <- runIO (eitherDecodeFileStrict' ("test/fixtures/proposals/" <> name <> ".json"))
    describe name $ case loaded of
      Left problem -> it "is a readable fixture" (expectationFailure problem)
      Right fixture -> do
        let text = fixtureText fixture
            sections = milestoneSections text
        forM_ (fixtureMilestones fixture) $ \milestone ->
          it ("Milestone " <> T.unpack (milestoneNumber milestone)) $
            case findSection (milestoneNumber milestone) sections of
              Nothing -> milestoneFound milestone `shouldBe` False
              Just section -> do
                let (criteria, scoped) = proposalCriteria text section (milestoneNumber milestone)
                milestoneFound milestone `shouldBe` True
                map (shown . itemOf) criteria `shouldBe` map shown (milestoneItems milestone)
                (length (scopedNotJudged scoped), scopedDropped scoped)
                  `shouldBe` (milestoneNotJudged milestone, milestoneProcess milestone)
        forM_ (fixtureBody fixture) $ \body ->
          it ("the body's Milestone " <> T.unpack (bodyMilestone body)) $
            map (shown . itemOf) (issueCriteria (Just (bodyMilestone body)) text)
              `shouldBe` map shown (bodyItems body)
