-- | Amounts of Canton Coin: how a text writes them, and those that the
-- delivery report gives and the proposal nowhere holds. The latter make no
-- check, since the review has no say in a payment: the comment gives them
-- under its header, beside what the proposal sets for the milestone
-- ("Dfreview.Post.Render.Notices").
module Dfreview.Checks.Amounts
  ( Amount (..)
  , coinAmounts
  , OtherAmount (..)
  , otherAmount
  ) where

import Control.Monad (guard)
import Data.Char (isAlpha, isAlphaNum, isSpace)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Ix (inRange)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown (ownText, shownLines)
import Dfreview.Regex (Regex, filledGroups, matches, regexI, regexSource)
import Dfreview.Spec.Reference (numKey)
import Dfreview.Spec.Sections.Names (refOf)
import Dfreview.Spec.Title (milestoneNumbers)
import Dfreview.Types.Milestone (Context (..), Proposal (..), ReportComment (..), Spec (..))
import Text.Read (readMaybe)

-- | An amount of Canton Coin.
data Amount = Amount
  { amountWords :: Text
  -- ^ Its number as the text writes it, and the unit.
  , amountCoins :: Integer
  -- ^ The whole coins it comes to, which tell whether two texts give the
  -- same amount.
  }
  deriving stock (Eq, Show)

-- | The amounts of Canton Coin in a text, as in @1,600,000 CC@, @1.6M CC@,
-- @CC 1,600,000@ or a table's cell after one that names the unit.
coinAmounts :: Text -> [Amount]
coinAmounts = numbersBy amountPattern

-- | An amount that the delivery report gives and the proposal does not.
data OtherAmount = OtherAmount
  { otherComment :: ReportComment
  -- ^ The comment of the report that gives it.
  , otherLine :: Int
  -- ^ The number of its line in that comment.
  , otherGiven :: [Amount]
  -- ^ The amounts on that line, each once.
  , otherSet :: [(Int, Amount)]
  -- ^ The amounts that the proposal sets for the milestone, each with the
  -- number of its line.
  }
  deriving stock (Eq, Show)

-- | The first line of the delivery report about funding or payment whose
-- amounts the proposal nowhere holds, where the proposal sets one for the
-- milestone. The grant's total and the amounts of its other milestones are in
-- the proposal, and a line that names another milestone is passed over.
otherAmount :: Context -> Maybe OtherAmount
otherAmount context = do
  proposal <- specProposal spec
  milestone <- numKey <$> specMilestone spec
  let set = amountsSet milestone proposal
      text = proposalText proposal
      -- the number of an amount such as 500,000CC is none by itself
      held = Set.fromList (map amountCoins (numbersBy numberPattern text <> coinAmounts text))
  guard (not (null set))
  listToMaybe
    [ OtherAmount{otherComment = comment, otherLine = number, otherGiven = given, otherSet = set}
    | comment <- contextDelivery context
    , (number, line) <- shownLines (ownText (reportBody comment))
    , matches paymentWords line
    , let named = milestoneNumbers line
    , null named || milestone `elem` named
    , given@(_ : _) <- [nubOrdOn amountCoins (largeOnes (coinAmounts line))]
    , not (any ((`Set.member` held) . amountCoins) given)
    ]
  where
    spec = contextSpec context

-- | The amounts that a proposal sets for the milestone with this number,
-- each once, with the number of its line: the value of a label or the start of
-- a table's cell, on a line about funding or payment in the milestone's
-- section, or on any line that starts with this milestone alone.
amountsSet :: Text -> Proposal -> [(Int, Amount)]
amountsSet milestone proposal =
  nubOrdOn
    (amountCoins . snd)
    [ (number, amount)
    | (number, line) <- shownLines (proposalText proposal)
    , (any (`inRange` number) (proposalSection proposal) && matches paymentWords line) || startsWithIt line
    , amount <- largeOnes (numbersBy valuePattern line)
    ]
  where
    startsWithIt line = (numKey <$> refOf (T.dropWhile (not . isAlphaNum) line)) == Just milestone

-- | The words on funding, a payment or a request for one. Any other request,
-- such as a pull request or a transfer request, is none.
paymentWords :: Regex
paymentWords = regexI "\\b(?:funding|payments?|payouts?|(?:we|grant|total) request|request(?:ed|ing))\\b"

-- | The amounts that can be a milestone's: one under 10,000 CC is a fee, or
-- what a test paid.
largeOnes :: [Amount] -> [Amount]
largeOnes = filter ((>= 10_000) . amountCoins)

-- | The numbers that a pattern made of 'numberWords' finds in a text, each as
-- an amount.
numbersBy :: Regex -> Text -> [Amount]
numbersBy found = mapMaybe amountOf . filledGroups found

-- | A number as 'numberWords' matches it, read as an amount.
amountOf :: Text -> Maybe Amount
amountOf written = coinsOf <$> readMaybe (T.unpack (T.filter (`notElem` (",'" :: String)) digits))
  where
    (digits, scale) = T.break (\c -> isAlpha c || isSpace c) written
    coinsOf value = Amount{amountWords = written <> " CC", amountCoins = round (value * factor)}
    factor :: Double
    factor = case T.toLower (T.strip scale) of
      "" -> 1
      "k" -> 1_000
      _ -> 1_000_000

-- | A number and its scale, if it has one, as the group of a pattern:
-- @1,600,000@, @1'600'000@, @1600k@ or @1.6 million@. Three digits follow the
-- last mark between thousands, so that @1,6@ is not read as sixteen.
numberWords :: Text
numberWords = "(?<![\\w.,'])(\\d(?:[\\d,']*[,']\\d{3}|\\d*)(?:\\.\\d+)?(?:[ \\t]*(?:k|m|million))?)"

-- | Any number.
numberPattern :: Regex
numberPattern = regexI (numberWords <> "(?!\\w)")

-- | A number with the unit after it, or before it when no word follows: in
-- @Payments in CC: 120,000 transfers@ that word is the number's unit. Such a
-- number is matched whole first, so that none is cut short to pass.
amountPattern :: Regex
amountPattern = regexI (numberWords <> "[ \\t*]*\\$?" <> unit <> "|\\b" <> unit <> "[ \\t*:|)]+(?>" <> numberWords <> ")(?![ \\t*]*\\w)")
  where
    unit = "(?:CC|Canton Coins?)\\b"

-- | An amount that a label gives or a table's cell starts with, but not one
-- for each month or another span of time, which is no sum for a milestone.
valuePattern :: Regex
valuePattern = regexI ("[|:][ \\t*]*(?:" <> regexSource amountPattern <> ")(?!" <> eachSpan <> ")")
  where
    eachSpan = "[ \\t*]*(?:/|(?:per|an?|each|every)\\b)?[ \\t]*(?:month|quarter|year)"
