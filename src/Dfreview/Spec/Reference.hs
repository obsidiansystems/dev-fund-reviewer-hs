-- | The PRs an issue names, and how milestone numbers are written: one
-- number, or a range or a list of several (@Milestones 1-3@, @M1\/M2@,
-- @Milestone 1 and 2@).
module Dfreview.Spec.Reference
  ( proposalPrs
  , proposalPr
  , Several (..)
  , listAfter
  , titleFrom
  , sameTitle
  , norm
  , numKey
  , compareNumbers
  , severalNamed
  , milestoneWord
  , numberPattern
  , shortWord
  ) where

import Data.Char (isAlpha, isAsciiLower, isDigit)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.List (unsnoc)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, allCaptures, capture, captures, firstGroups, matches, regex, regexI, replaceAll)
import Dfreview.Text (oneLine)
import Text.Read (readMaybe)

-- | The PRs an issue names: the @#N@ of its title first, then every
-- @canton-dev-fund\/pull\/N@ or @canton-dev-fund\/issues\/N@ link its body shows.
-- Each number appears once, at most three. When there are none, it is the
-- number of two to four digits right before the title's word "milestone", as in
-- @Wallet Kit V2 97 - Milestone 2@.
proposalPrs :: Text -> Text -> [Int]
proposalPrs title body =
  if null marked then inTitle barePattern else take 3 (nubOrd marked)
  where
    marked = inTitle markedPattern <> bodyPrs
    -- the number in the first match of a pattern with one group
    inTitle pattern = maybeToList (readInt =<< capture pattern title)
    bodyPrs =
      concatMap (mapMaybe readInt) (allCaptures (regexI "canton-dev-fund/(?:pull|issues)/(\\d+)") (Md.visible body))
    readInt = readMaybe . T.unpack

-- | A PR's number as GitHub writes it, after a @#@.
markedPattern :: Regex
markedPattern = regex "#(\\d+)"

-- | A number with nothing before it that would make it a version or a part of a
-- word, then the word "milestone", with a dash or a colon between them or none.
barePattern :: Regex
barePattern = regexI ("(?<![\\w.-])(\\d{2,4})\\s*[-–—:]?\\s*\\b" <> milestoneWord <> "\\b")

-- | The first PR an issue names, which is the one the loader reads first.
proposalPr :: Text -> Text -> Maybe Int
proposalPr title body = listToMaybe (proposalPrs title body)

-- | The word "milestone" as the Fund's titles and headings write it, with
-- the misspelt "mileston". As a pattern, to be matched without case.
milestoneWord :: Text
milestoneWord = "milestone?s?"

-- | A milestone's number: digits, at most one more part after a full
-- stop, and at most a letter before or after (@3a@, @A1@, @1.2@). Never an
-- M before the digits, since @M1@ is Milestone 1.
numberPattern :: Text
numberPattern = "[A-LN-Z]?\\d+(?:\\.\\d+)?[a-z]?"

-- | The short word @M@ where a pattern reads it without case: its digits
-- come next, so @MA1@ and @MP3@ are no milestones.
shortWord :: Text
shortWord = "m(?=\\s*#?\\s*\\d)"

-- | @"01.2"@ is @"1.2"@ and @"3B"@ is @"3b"@, so two writings of one number compare equal.
numKey :: Text -> Text
numKey number = T.intercalate "." (map partKey (T.splitOn "." number))
  where
    partKey part
      | T.all isDigit part = maybe part (T.pack . show) (readMaybe (T.unpack part) :: Maybe Integer)
      | otherwise = T.toLower part

-- | Milestone numbers in reading order: @"2"@ before @"10"@, @"3a"@ before
-- @"3b"@, @"1.2"@ before @"1.10"@, and a number before a letter.
compareNumbers :: Text -> Text -> Ordering
compareNumbers a b = compare (pieces (numKey a)) (pieces (numKey b))

-- | A piece of a milestone's number, in the order pieces sort in.
data Piece = Mark Text | Digits Integer | Letters Text
  deriving stock (Eq, Ord)

pieces :: Text -> [Piece]
pieces text = case T.uncons text of
  Nothing -> []
  Just (c, _) ->
    let (run, rest) = spanBy c
     in mkPiece c run : pieces rest
  where
    spanBy c
      | isDigit c = T.span isDigit text
      | isAlpha c = T.span isAlpha text
      | otherwise = T.break (\x -> isDigit x || isAlpha x) text
    mkPiece c run
      | isDigit c = Digits (fromMaybe 0 (readMaybe (T.unpack run)))
      | isAlpha c = Letters run
      | otherwise = Mark run

-- | The milestones that a range or a list after a first number names.
data Several = Several
  { severalNumbers :: Maybe [Text]
  -- ^ The first number and those after it; 'Nothing' for a range or a list
  -- the bot cannot read.
  , severalLength :: Int
  -- ^ How many characters after the first number the range or list takes.
  }
  deriving stock (Eq, Show)

-- | The range or the list that follows a milestone's first number, when
-- one does. The second argument is the text after the number, and the
-- third says whether the word before it was plural.
--
-- A hyphen or two full stops with no blanks, @to@ and @through@ make a
-- range. A slash, a comma, @and@ and @&@ make a list, whose next number
-- has at most two digits, so that an amount or a year after a comma is no
-- milestone (@Milestone 4, 100,000 CC@). A hyphen between blanks makes a
-- range only after a plural word or before another milestone word
-- (@Milestones 1 - 3@, @Milestone 1 - Milestone 3@), since
-- @Milestone 2 - 4 weeks@ is a title.
listAfter :: Text -> Text -> Bool -> Maybe Several
listAfter first rest0 plural = go [first] 0 False rest0
  where
    next = if maybe False (isAlpha . fst) (T.uncons first) then nextLettered else nextPlain
    go numbers taken unread rest = case firstGroups next rest of
      Just (whole, [tight, slash, list, to, spaced, word, number])
        | not (stops spaced slash list word number) ->
            let taken' = taken + T.length whole
                rest' = T.drop (T.length whole) rest
                ranged = any (not . T.null) [tight, to, spaced]
                range = rangeAfter (maybe first snd (unsnoc numbers)) number
                (numbers', unread')
                  | unread = (numbers, True)
                  | ranged = maybe (numbers, True) (\more -> (numbers <> more, False)) range
                  | otherwise = (numbers <> [number], False)
             in go numbers' taken' (unread' || length numbers' > maxSeveral) rest'
      _ -> done numbers taken unread
    stops spaced slash list word number =
      (not (T.null spaced) && not plural && T.null word)
        || (not (T.null slash && T.null list) && not (matches listed number))
    done numbers taken unread
      | taken == 0 = Nothing
      | otherwise =
          Just Several{severalNumbers = if unread then Nothing else Just (nubOrdOn numKey numbers), severalLength = taken}

-- | The most milestones one title can name. A longer range or list is not
-- read, so no title makes the loader go on and on.
maxSeveral :: Int
maxSeveral = 10

readDigits :: Text -> Maybe Integer
readDigits n = if T.all isDigit n then readMaybe (T.unpack n) else Nothing

-- | The milestones after the first up to the second of a range. The two
-- ends must share every part but the last, which is a whole number in
-- both and does not run backwards: @5.1@ to @5.3@ gives @5.2@ and @5.3@.
rangeAfter :: Text -> Text -> Maybe [Text]
rangeAfter a b = do
  (headA, lastA) <- unsnoc (T.splitOn "." a)
  (headB, lastB) <- unsnoc (T.splitOn "." b)
  from <- readDigits lastA
  to <- readDigits lastB
  let prefix = T.concat (map (<> ".") headA)
  if length headA == length headB && map numKey headA == map numKey headB && to >= from
    then Just [prefix <> T.pack (show k) | k <- take (maxSeveral + 1) [from + 1 .. to]]
    else Nothing

-- | What joins two milestones of a range or a list, then an optional @M@
-- or @Milestone@, an optional @#@ and the next number. The groups: a tight
-- hyphen or two full stops, a slash, a list word, @to@ or @through@, a
-- spaced hyphen, the milestone word, and the number.
nextWith :: Text -> Regex
nextWith number =
  regexI
    ( "\\A(?:([-–—]|\\.\\.)\\s*|(/)\\s*|\\s*(,\\s*(?:and\\b|&)?|&|and\\b)\\s*|\\s*((?:to|through)\\b)\\s*|\\s+([-–—])\\s+)"
        <> "(m(?:ilestone?s?)?\\s*)?#?\\s*("
        <> number
        <> ")\\+?(?=[^\\w%]|\\z)"
    )

nextPlain, nextLettered :: Regex
nextPlain = nextWith "\\d+(?:\\.\\d+)?[a-z]?"
nextLettered = nextWith numberPattern

-- | A number that a list can go on with: one or two digits.
listed :: Regex
listed = regexI "\\A[a-z]?\\d{1,2}(?:\\.\\d+)?[a-z]?\\z"

-- | The name in what follows a milestone's number: @": Name"@,
-- @" (BUILD): Name"@ and @" (Performance Based)"@ give the name.
titleFrom :: Text -> Text
titleFrom rest = T.strip (unlead named)
  where
    unlead = replaceAll leadingMarks ""
    start = unlead (T.strip rest)
    named = case captures bracketed start of
      Just [inside, after] -> if T.null after then inside else after
      _ -> start
    leadingMarks = regex "\\A[:.;\\-–—]+\\s*"
    bracketed = regex "\\A\\(([^)]*)\\)\\s*[:.;\\-–—]?\\s*(.*)\\z"

-- | A text as titles are compared: in small letters, with every run of
-- other characters than letters and digits as one blank.
norm :: Text -> Text
norm = oneLine . T.map (\c -> if isAsciiLower c || isDigit c then c else ' ') . T.toLower . Md.plain

-- | Whether two titles name the same thing: they are the same, or the
-- shorter, of at least six characters, stands in the longer as whole words.
sameTitle :: Maybe Text -> Maybe Text -> Bool
sameTitle a b
  | T.null x || T.null y = False
  | x == y = True
  | otherwise = T.length short >= 6 && (" " <> short <> " ") `T.isInfixOf` (" " <> long <> " ")
  where
    x = maybe "" norm a
    y = maybe "" norm b
    (short, long) = if T.length x <= T.length y then (x, y) else (y, x)

-- | @"Milestones 1 to 3"@ for a run of whole numbers, else
-- @"Milestones 1 and 2"@ or @"Milestones 1, 3 and 5"@.
severalNamed :: [Text] -> Text
severalNamed numbers = "Milestones " <> if run then firstToLast else andList numbers
  where
    values = mapM readDigits numbers
    run = length numbers > 2 && maybe False consecutive values
    consecutive vs = and (zipWith (\v w -> w == v + 1) vs (drop 1 vs))
    firstToLast = case (numbers, unsnoc numbers) of
      (first : _, Just (_, final)) -> first <> " to " <> final
      _ -> ""
    andList xs = case unsnoc xs of
      Just (before, final) | length xs >= 3 -> T.intercalate ", " before <> " and " <> final
      _ -> T.intercalate " and " xs
