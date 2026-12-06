-- | The PRs an issue names and the milestone its title names, and how
-- milestone numbers are written: one number, or a range or a list of
-- several (@Milestones 1-3@, @M1\/M2@, @Milestone 1 and 2@).
module Dfreview.Spec.Reference
  ( proposalPrs
  , proposalPr
  , MilestoneRef (..)
  , milestoneOf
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
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, allCaptures, captures, firstGroups, located, matches, regex, regexI, replaceAll)
import Text.Read (readMaybe)

-- | The PRs an issue names: the @#N@ of its title first, then every
-- @canton-dev-fund\/pull\/N@ or @canton-dev-fund\/issues\/N@ link its body shows.
-- Each number appears once, at most three.
proposalPrs :: Text -> Text -> [Int]
proposalPrs title body =
  take 3 (nubOrd (titlePrs <> bodyPrs))
  where
    titlePrs = concatMap (mapMaybe readInt) (take 1 (allCaptures (regexI "#(\\d+)") title))
    bodyPrs =
      concatMap (mapMaybe readInt) (allCaptures (regexI "canton-dev-fund/(?:pull|issues)/(\\d+)") (Md.visible body))
    readInt = readMaybe . T.unpack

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
      | not (T.null part) && T.all isDigit part = maybe part (T.pack . show) (readMaybe (T.unpack part) :: Maybe Integer)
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
  Just (c, _)
    | isDigit c -> let (run, rest) = T.span isDigit text in Digits (fromMaybe 0 (readMaybe (T.unpack run))) : pieces rest
    | isAlpha c -> let (run, rest) = T.span isAlpha text in Letters run : pieces rest
    | otherwise -> let (run, rest) = T.break (\x -> isDigit x || isAlpha x) text in Mark run : pieces rest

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
                ranged = not (T.null tight && T.null to && T.null spaced)
                range = rangeAfter (fromMaybe first (fmap snd (unsnoc numbers))) number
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

-- | The milestones after the first up to the second of a range. The two
-- ends must share every part but the last, which is a whole number in
-- both and does not run backwards: @5.1@ to @5.3@ gives @5.2@ and @5.3@.
rangeAfter :: Text -> Text -> Maybe [Text]
rangeAfter a b = do
  (headA, lastA) <- unsnoc (T.splitOn "." a)
  (headB, lastB) <- unsnoc (T.splitOn "." b)
  from <- whole lastA
  to <- whole lastB
  if length headA == length headB && map numKey headA == map numKey headB && to >= from
    then Just [T.concat (map (<> ".") headA) <> T.pack (show k) | k <- take (maxSeveral + 1) [from + 1 .. to]]
    else Nothing
  where
    whole part
      | not (T.null part) && T.all isDigit part = readMaybe (T.unpack part) :: Maybe Integer
      | otherwise = Nothing

-- | What joins two milestones of a range or a list, then an optional @M@
-- or @Milestone@, an optional @#@ and the next number. The groups: a tight
-- hyphen or two full stops, a slash, a list word, @to@ or @through@, a
-- spaced hyphen, the milestone word, and the number.
nextWith :: Text -> Regex
nextWith number =
  regexI
    ( "^(?:([-–—]|\\.\\.)\\s*|(/)\\s*|\\s*(,\\s*(?:and\\b|&)?|&|and\\b)\\s*|\\s*((?:to|through)\\b)\\s*|\\s+([-–—])\\s+)"
        <> "(m(?:ilestone?s?)?\\s*)?#?\\s*("
        <> number
        <> ")\\+?(?=[^\\w%]|$)"
    )

nextPlain, nextLettered :: Regex
nextPlain = nextWith "\\d+(?:\\.\\d+)?[a-z]?"
nextLettered = nextWith numberPattern

-- | A number that a list can go on with: one or two digits.
listed :: Regex
listed = regexI "^[a-z]?\\d{1,2}(?:\\.\\d+)?[a-z]?$"

-- | The milestone a title names.
data MilestoneRef = MilestoneRef
  { refNumber :: Maybe Text
  -- ^ The one milestone it names.
  , refTitle :: Maybe Text
  -- ^ The milestone's name after its number, when the title gives one.
  , refSeveral :: [Text]
  -- ^ The milestones it names when it names more than one.
  , refUnread :: Bool
  -- ^ Whether it says "milestone" in a way the bot cannot read: with no
  -- number, or with a range or a list it cannot read.
  }
  deriving stock (Eq, Show)

-- | The milestone an issue's title names. A title written by hand starts
-- with the proposal's own title, which can hold a "Phase 2" or a
-- "Milestone" of its own, so the text after @#N@ is read first, and then
-- the whole title, of which the last milestone word counts.
milestoneOf :: Text -> MilestoneRef
milestoneOf title = case afterPr of
  Nothing -> maybe none fromHead (findIn seen True)
  Just after -> case findIn after False of
    Just found -> fromHead found
    Nothing
      | matches hasWord after -> maybe none{refUnread = True} fromHead (fmap snd (unsnoc (wordsOf seen)))
      | otherwise -> maybe none fromHead (findIn seen True)
  where
    seen = Md.plain title
    afterPr = case captures (regex "#\\d+(.*)$") seen of
      Just [after] -> Just after
      _ -> Nothing
    none = MilestoneRef{refNumber = Nothing, refTitle = Nothing, refSeveral = [], refUnread = matches hasWord seen}

    -- a milestone word with its number, what follows it, and whether the word is plural
    wordsOf text = go 0 (located milestoneWithNumber text)
      where
        go _ [] = []
        go reached ((at, whole, groups) : more)
          -- a milestone inside the list of the one before it is that list's
          | at < reached = go reached more
          | otherwise = case groups of
              [word, number] ->
                let rest = T.drop (at + T.length whole) text
                    plural = "s" `T.isSuffixOf` T.toLower word
                    list = listAfter number rest plural
                 in (number, rest, list) : go (at + T.length whole + maybe 0 severalLength list) more
              _ -> go reached more
    findIn text lastOne = case (if lastOne then fmap snd . unsnoc else listToMaybe) (wordsOf text) of
      Just found -> Just found
      Nothing -> case located phaseWithNumber text <> located shortWithNumber text of
        (at, whole, [number]) : _ ->
          let rest = T.drop (at + T.length whole) text
           in Just (number, rest, listAfter number rest False)
        _ -> Nothing

    fromHead (number, rest, list) = case list of
      Just several -> case severalNumbers several of
        Nothing -> none{refUnread = True}
        Just [_] -> none{refNumber = Just number, refUnread = False}
        Just numbers -> none{refSeveral = numbers, refUnread = False}
      Nothing ->
        let name = if matches titleStart rest then titleFrom rest else ""
         in none{refNumber = Just number, refTitle = if T.null name then Nothing else Just name, refUnread = False}

milestoneWithNumber :: Regex
milestoneWithNumber = regexI ("\\b(" <> milestoneWord <> ")\\s*#?\\s*(" <> numberPattern <> ")\\+?(?=\\W|$)")

phaseWithNumber :: Regex
phaseWithNumber = regexI ("\\b(?:phase|stage|tranche)\\s*#?\\s*(" <> numberPattern <> ")\\+?(?=\\W|$)")

-- | A capital M with its number, and at most a small letter after the
-- digits: @M2M@ is no milestone.
shortWithNumber :: Regex
shortWithNumber = regex "\\bM(\\d+(?:\\.\\d+)?[a-z]?)(?=\\W|$)"

hasWord :: Regex
hasWord = regexI ("\\b" <> milestoneWord <> "\\b")

-- | What starts a milestone's name after its number: a separator, after
-- an optional note in brackets.
titleStart :: Regex
titleStart = regex "^\\s*(?:\\([^)]*\\)\\s*)?[:.\\-–—]"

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
    bracketed = regex "\\A\\(([^)]*)\\)\\s*[:.;\\-–—]?\\s*(.*)$"

-- | A text as titles are compared: in small letters, with every run of
-- other characters than letters and digits as one blank.
norm :: Text -> Text
norm = T.unwords . T.words . T.map (\c -> if isAsciiLower c || isDigit c then c else ' ') . T.toLower . Md.plain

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
    values = mapM (\n -> if T.all isDigit n then readMaybe (T.unpack n) :: Maybe Integer else Nothing) numbers
    run = length numbers > 2 && maybe False (\vs -> and (zipWith (\v w -> w == v + 1) vs (drop 1 vs))) values
    firstToLast = case (numbers, unsnoc numbers) of
      (first : _, Just (_, final)) -> first <> " to " <> final
      _ -> ""
    andList xs = case unsnoc xs of
      Just (before, final) | length xs >= 3 -> T.intercalate ", " before <> " and " <> final
      _ -> T.intercalate " and " xs
