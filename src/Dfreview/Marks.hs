-- | The @\/wrong@ marks on the bot's reports, counted the way Milestone 3 of
-- the proposal counts them: what share of the lines the bot posted were
-- marked wrong by a listed reviewer who is neither team staff nor a grantee.
--
-- The pure part reads the ids that lead lines of the bot comment, says who
-- made each mark, and counts each line once, however many people marked
-- it. "Dfreview.Marks.Issue" lists the marks of one issue.
module Dfreview.Marks
  ( -- * A line of the bot's comment
    LineKind (..)
  , allLineKinds
  , PostedLine (..)
  , postedLines

    -- * Who made a mark
  , MarkedBy (..)
  , markedBy

    -- * The measure
  , KindStats (..)
  , MarkSummary (..)
  , summarize
  , markedLine
  ) where

import Data.Aeson (ToJSON (..), genericToJSON)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Json (enumOptions)
import Dfreview.Marks.Command (Mark (..))
import Dfreview.Regex (Regex, allCaptures, regex)
import Dfreview.Text (linesOf)
import Dfreview.Types.People (People (..), Person (..))
import GHC.Generics (Generic)

-- | What kind of line an id leads. Gates, evidence and runs names no verdict
-- or finding, so Milestone 3 does not count them.
data LineKind
  = VerdictLine
  | HeadsUpLine
  | GateLine
  | EvidenceLine
  | CodeCheckLine
  | RunLine
  | OtherLine
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Every kind, in the order the report shows them.
allLineKinds :: [LineKind]
allLineKinds = [minBound .. maxBound]

-- | One line of the bot's comment that carries an id.
data PostedLine = PostedLine
  { postedLineId :: Text
  , postedLineKind :: LineKind
  , postedLineLabel :: Maybe Text
  -- ^ The criterion label the line names, such as @D2@ or @A1@.
  }
  deriving stock (Eq, Show)

-- ---------------------------------------------------------------------------
-- The lines of the bot's comment

-- | The first occurrence of each id that leads a line of the bot's comment,
-- with the section the line is in. Fenced code and HTML comments are skipped.
postedLines :: Text -> [PostedLine]
postedLines body = reverse (snd (foldl' step (start, []) numbered))
  where
    numbered = zip [1 :: Int ..] (linesOf body)
    start = Scan{scanSection = Nothing, scanFence = False, scanSeen = Set.empty}

    step (scan@(Scan section fence seen), acc) (_, line)
      | isFence line = (scan{scanFence = not fence}, acc)
      | fence = (scan, acc)
      | T.isPrefixOf "<!--" (T.stripStart line) = (scan, acc)
      | Just newSection <- headingSection line = (scan{scanSection = newSection}, acc)
      | Just ident <- leadingId line
      , not (Set.member ident seen) =
          let kind = kindOf section line
           in (scan{scanSeen = Set.insert ident seen}, PostedLine{postedLineId = ident, postedLineKind = kind, postedLineLabel = labelOf line} : acc)
      | otherwise = (scan, acc)

-- | The section a heading starts, or 'Nothing' when the line is no heading.
headingSection :: Text -> Maybe (Maybe Section)
headingSection line
  | not (T.isPrefixOf "#" (T.stripStart line)) = Nothing
  | otherwise = Just (sectionOf (T.stripStart line))
  where
    sectionOf heading
      | "Gates" `T.isPrefixOf` after heading = Just SGates
      | "Evidence check" `T.isPrefixOf` after heading = Just SEvidence
      | "Runs" `T.isPrefixOf` after heading = Just SRuns
      | "Findings from the code checks" `T.isPrefixOf` after heading = Just SChecks
      | "Criteria" `T.isPrefixOf` after heading = Just SCriteria
      | "Heads-ups" `T.isPrefixOf` after heading = Just SHeadsUps
      | otherwise = Nothing
    after = T.stripStart . T.dropWhile (== '#')

-- | The kind of a line, from the section it is in and, in the criteria, its
-- own word.
kindOf :: Maybe Section -> Text -> LineKind
kindOf section line = case section of
  Just SGates -> GateLine
  Just SEvidence -> EvidenceLine
  Just SRuns -> RunLine
  Just SChecks -> CodeCheckLine
  Just SHeadsUps -> HeadsUpLine
  Just SCriteria
    | "Heads-up" `T.isInfixOf` line -> HeadsUpLine
    | otherwise -> VerdictLine
  Just SOther -> OtherLine
  Nothing -> OtherLine

data Section = SGates | SEvidence | SRuns | SChecks | SCriteria | SHeadsUps | SOther

data Scan = Scan
  { scanSection :: Maybe Section
  , scanFence :: Bool
  , scanSeen :: Set Text
  }

isFence :: Text -> Bool
isFence line =
  let stripped = T.dropWhile (== ' ') line
   in T.isPrefixOf "```" stripped || T.isPrefixOf "~~~" stripped

-- | The id that leads a list item or a table row of the comment.
leadingId :: Text -> Maybe Text
leadingId line = listToMaybe (concatMap (take 1) (allCaptures idPattern line))

idPattern :: Regex
idPattern = regex "^\\s*(?:[-*+]\\s+|\\d+[.)]\\s+|\\|\\s*)?(?:\\*\\*|__)?`([0-9a-f]{6})`"

-- | The first criterion label of a line.
labelOf :: Text -> Maybe Text
labelOf line = listToMaybe (concatMap (take 1) (allCaptures labelPattern line))

labelPattern :: Regex
labelPattern = regex "(?<![A-Za-z0-9-])([AD][1-9][0-9]{0,2})(?![A-Za-z0-9-])"

-- ---------------------------------------------------------------------------
-- Who made a mark

-- | Who made a mark, on the issue it is on.
data MarkedBy
  = -- | A listed reviewer outside both teams and the grant. Only these
    -- marks count.
    ByReviewer
  | -- | In the issue's grantee set.
    ByGrantee
  | -- | Staff of one of the bot's two teams.
    ByTeam
  | -- | Not a listed reviewer.
    ByOther
  deriving stock (Eq, Show, Generic)

instance ToJSON MarkedBy where toJSON = genericToJSON (enumOptions "By" '-')

-- | Who a login is on an issue with these grantees: team staff first, then
-- a grantee, then a listed reviewer.
markedBy :: People -> [Text] -> Text -> MarkedBy
markedBy people grantees login
  | Just person <- listed, isJust (personTeam person) = ByTeam
  | T.toLower login `elem` map T.toLower grantees = ByGrantee
  | isJust listed = ByReviewer
  | otherwise = ByOther
  where
    listed = Map.lookup (T.toLower login) (peopleByLogin people)

-- ---------------------------------------------------------------------------
-- The measure

-- | How one kind of line fared.
data KindStats = KindStats
  { statsKind :: LineKind
  , statsPosted :: Int
  -- ^ Lines of this kind in the report.
  , statsMarked :: Int
  -- ^ Of those, lines marked wrong by a listed reviewer outside both teams
  -- and the grant.
  , statsShare :: Double
  -- ^ 'statsMarked' divided by 'statsPosted', or 0 for no line.
  }
  deriving stock (Eq, Show)

-- | The measure over one report.
newtype MarkSummary = MarkSummary {summaryKinds :: [KindStats]}
  deriving stock (Eq, Show)

-- | Count each line once, however many eligible reviewers marked it. A
-- listed reviewer counts when they are neither team staff nor a grantee of
-- this issue; everyone else's marks are ignored.
summarize :: People -> [Text] -> [PostedLine] -> [(Text, Mark)] -> MarkSummary
summarize people grantees postedLines_ marks =
  MarkSummary (map row allLineKinds)
  where
    eligibleMarks = [mark | (author, mark) <- marks, markedBy people grantees author == ByReviewer]
    marked :: Map LineKind (Set Text)
    marked =
      foldl'
        (\acc (line, _mark) -> Map.insertWith Set.union (postedLineKind line) (Set.singleton (postedLineId line)) acc)
        Map.empty
        [(line, mark) | mark <- eligibleMarks, line <- postedLines_, namesLine mark line]
    posted kind = length [() | line <- postedLines_, postedLineKind line == kind]
    row kind =
      let count = posted kind
          wrong = maybe 0 Set.size (Map.lookup kind marked)
       in KindStats
            { statsKind = kind
            , statsPosted = count
            , statsMarked = wrong
            , statsShare = if count == 0 then 0 else fromIntegral wrong / fromIntegral count
            }

-- | Whether a mark names a posted line, by its id or by its criterion label.
namesLine :: Mark -> PostedLine -> Bool
namesLine mark line =
  markTarget mark == T.toLower (postedLineId line)
    || maybe False ((== markTarget mark) . T.toUpper) (postedLineLabel line)

-- | The line of the report a mark names: the line with its id, whatever its
-- kind, or for a criterion label the criterion's verdict or heads-up line.
-- 'Nothing' when the report has no such line.
markedLine :: [PostedLine] -> Mark -> Maybe PostedLine
markedLine posted mark = find names posted
  where
    names line =
      markTarget mark == T.toLower (postedLineId line)
        || (postedLineKind line `elem` [VerdictLine, HeadsUpLine] && maybe False ((== markTarget mark) . T.toUpper) (postedLineLabel line))
