-- | The @\/wrong@ marks on the bot's reports, counted the way Milestone 3 of
-- the proposal counts them: what share of the lines the bot posted were
-- marked wrong by a listed reviewer who is neither team staff nor a grantee.
--
-- The pure part reads the ids that lead lines of the bot comment, reads the
-- marks of the issue, and counts each line once, however many people marked
-- it. The one IO function reads those two things from GitHub.
module Dfreview.Marks
  ( -- * A line of the bot's comment
    LineKind (..)
  , allLineKinds
  , PostedLine (..)
  , postedLines

    -- * A mark
  , Mark (..)
  , parseMark

    -- * The measure
  , KindStats (..)
  , MarkSummary (..)
  , summarize
  , marksOfIssue
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.GitHub (Comment (..), GitHub, describeError, getComments)
import Dfreview.Regex (Regex, allCaptures, captures, regex, regexI)
import Dfreview.State (findBotComment)
import Dfreview.Text (cut, linesOf)
import Dfreview.Types.People (People (..), Person (..))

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

-- | One @\/wrong@ mark: the line it names, and why.
data Mark = Mark
  { markTarget :: Text
  -- ^ A line id in lower case, or a criterion label in upper case.
  , markReason :: Text
  }
  deriving stock (Eq, Show)

-- | One @\/wrong <id> [reason]@ command, or 'Nothing' when the comment is not one.
parseMark :: Text -> Maybe Mark
parseMark body = do
  groups <- captures markPattern (firstLineOf body)
  case groups of
    target : reason : _ -> Just Mark{markTarget = normalTarget target, markReason = reasonOf reason (drop 1 (linesOf body))}
    _ -> Nothing
  where
    reasonOf first rest = trim (T.intercalate " " (first : filter (not . isQuoted) rest))
    isQuoted line = T.isPrefixOf ">" (T.stripStart line)
    trim = cut 1000 . T.unwords . T.words

-- | A line id in lower case, a criterion label in upper case.
normalTarget :: Text -> Text
normalTarget target
  | T.length target == 6 && T.all (`elem` ("0123456789abcdef" :: String)) (T.toLower target) = T.toLower target
  | otherwise = T.toUpper target

firstLineOf :: Text -> Text
firstLineOf = T.dropWhileEnd (== '\r') . T.takeWhile (/= '\n')

markPattern :: Regex
markPattern = regexI "^/wrong\\s+[#`]*([0-9a-f]{6}|[ad][1-9]\\d{0,2})[`:,.;)]*(?:\\s+(.*))?$"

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
    granteeSet = Set.fromList (map T.toLower grantees)
    eligible (author, _) = case Map.lookup (T.toLower author) (peopleByLogin people) of
      Nothing -> False
      Just person ->
        isNothing (personTeam person)
          && not (Set.member (T.toLower (personLogin person)) granteeSet)
    eligibleMarks = [mark | (author, mark) <- marks, eligible (author, mark)]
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

-- | The marks on one issue's bot comment, read from GitHub. The report is the
-- oldest bot comment that starts with the marker, as the state reads it.
marksOfIssue :: GitHub -> People -> Text -> [Text] -> Int -> IO MarkSummary
marksOfIssue gh people botLogin grantees issue = do
  answer <- getComments gh fundRepo issue
  comments <- either (fail . T.unpack . describeError) pure answer
  report <- maybe (fail ("# " ++ show issue ++ " has no bot comment to count marks against")) pure (findBotComment botLogin comments)
  let posted = postedLines (commentBody report)
      marks =
        [ (commentAuthor comment, mark)
        | comment <- comments
        , T.toLower (commentAuthor comment) /= T.toLower botLogin
        , Just mark <- [parseMark (commentBody comment)]
        ]
  pure (summarize people grantees posted marks)
