-- | The held-out guard: no issue of the draw's guard list may appear in
-- the folders the bot learns from (@prompts@, @knowledge@, @criteria@,
-- @config@ and @calibration@). The pure part finds every reference form
-- the scanner knows, and every bare number equal to a held-out one, so a
-- data file keyed some other way still fails the guard; the IO part walks
-- the guarded folders and reads every file (eval/METHOD.md section 9).
module Dfreview.Eval.Guard
  ( -- * Finding references
    refsIn
  , bareTokensIn

    -- * The guard
  , guardedFolders
  , calibrationFile
  , Hit (..)
  , guardHits
  , guardFiles
  , rootProblem
  , guardRoot
  ) where

import Control.Applicative ((<|>))
import Control.Monad (filterM, forM)
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.Containers.ListUtils (nubOrd)
import Data.List (find, sort, sortOn)
import Data.Maybe (mapMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Text (sentenceList)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (makeRelative, (</>))
import Text.Read (readMaybe)

-- | Every Fund issue number a text refers to, each once, in number order.
-- The forms the scanner knows: @#N@ with an optional repo before the mark,
-- a range between two marks; @.../issues/N@ and @.../pull/N@ in an
-- address; and the words @issue N@ and @issues N, M and K@.
refsIn :: Text -> [Int]
refsIn text = sort (nubOrd (hashRefs <> hashAfterDigit text <> pathRefs <> wordRefs))
  where
    hashRefs = hashNumbers text
    pathRefs = pathNumbers text
    wordRefs = wordNumbers text

-- | The first number after every @#@, with the scan continuing after it.
-- A range such as @#468–#471@ yields every number it spans, up to 200.
hashNumbers :: Text -> [Int]
hashNumbers = go
  where
    go t = case T.breakOn "#" t of
      (before, rest)
        | T.null rest -> []
        | repoOrWord before -> numberOrNext (T.drop 1 rest)
        | otherwise -> go (T.drop 1 rest)
    -- a mark of ours: no digit right before it
    repoOrWord before = case T.unsnoc (T.stripEnd before) of
      Nothing -> True
      Just (_, c) -> not (isDigit c)
    numberOrNext t =
      let (digits, tail') = T.span isDigit t
       in case asNumber digits of
            Just n -> n : rangeAfter n tail' <> go tail'
            Nothing -> go tail'
    rangeAfter start t = case T.uncons (T.stripStart t) of
      Just (c, rest)
        | c `elem` ("–—-" :: String) ->
            let afterMark = T.stripStart rest
                digits = T.span isDigit (T.dropWhile (== '#') afterMark)
             in case asNumber (fst digits) of
                  Just end | end > start && end - start <= 200 -> [start + 1 .. end]
                  _ -> []
      _ -> []

-- | The number after the first @#@ of each line, even where a digit stands
-- right before the mark, which 'hashNumbers' skips: @PR 78 #468@ reads 468.
hashAfterDigit :: Text -> [Int]
hashAfterDigit = mapMaybe (asNumber . T.takeWhile isDigit . T.drop 1 . snd . T.breakOn "#") . T.lines

-- | An @issues/N@ or @pull/N@ reference: read every slash-separated tail
-- of the text, so the folders before @issues/12.md@ do not hide it.
pathNumbers :: Text -> [Int]
pathNumbers text = concatMap inTail (tails text)
  where
    -- the text, then what follows each of its slashes
    tails t = t : [T.drop 1 rest | (_, rest) <- T.breakOnAll "/" t]
    -- "pulls" before "pull", so that the longer word is the one dropped
    inTail t = case find (`T.isPrefixOf` t) ["issues", "pulls", "pull"] of
      Nothing -> []
      Just w -> maybeToList (asNumber (T.takeWhile isDigit (T.drop (T.length w + 1) t)))

-- | @issue N@, @issues N, M and K@, and @milestone issue N@: numbers of
-- three digits or more after the word.
wordNumbers :: Text -> [Int]
wordNumbers text = go (T.toLower text)
  where
    go t = case breakIssue t of
      Nothing -> []
      Just rest -> let (numbers, rest') = numberList rest in numbers <> go rest'
    breakIssue t = case T.breakOn "issue" t of
      (_, rest)
        | T.null rest -> Nothing
      (before, rest) ->
        let after = T.drop (T.length "issue") rest
            atBoundary = case T.unsnoc before of
              Nothing -> True
              Just (_, c) -> not (isAlphaNum c) && c /= '_'
         in if not atBoundary
              then breakIssue (T.drop 1 rest)
              else case T.stripPrefix "s" after of
                Just plural | beginsNumber plural -> Just plural
                _ | beginsNumber after -> Just after
                _ -> breakIssue (T.drop 1 rest)
    beginsNumber t = case T.uncons (T.dropWhile isSpace t) of
      Just (c, _) -> isDigit c
      Nothing -> False
    numberList t =
      let (digits, rest) = T.span isDigit (T.dropWhile (\c -> isSpace c || c == ',') t)
       in case asNumber digits of
            Just n | T.length digits >= 3 -> (n : moreAfter rest, rest)
            _ -> ([], rest)
      where
        moreAfter rest =
          let rest' = dropJoiner rest
           in if beginsNumber rest' then fst (numberList rest') else []
        dropJoiner u =
          let u' = T.dropWhile (\c -> isSpace c || c `elem` (",;&" :: String)) u
           in maybe u' (T.dropWhile isSpace) (T.stripPrefix "and " u' <|> T.stripPrefix "to " u')

-- | A number of zero or more, or 'Nothing' when the text is not only digits.
asNumber :: Text -> Maybe Int
asNumber digits
  | T.null digits || not (T.all isDigit digits) = Nothing
  | otherwise = readMaybe (T.unpack digits)

-- | Every bare occurrence of one of the numbers: a @[1-9]\d*@ with no
-- letter or digit next to it, and not the part after a decimal point.
-- Percent escapes (@%7C@) separate what they join, as they separate the
-- parts of a board address.
bareTokensIn :: Text -> Set Int -> [Int]
bareTokensIn text numbers = Set.toList (Set.fromList (filter (`Set.member` numbers) (mapMaybe token pieces)))
  where
    pieces = T.split (`T.elem` separators) (T.replace "%7C" " " (T.replace "%7c" " " text))
    separators = " \t\n\r(),;\"|/#:?=&[]{}*+!@$%^<>~`'-"
    -- no leading zero, so neither "0" nor "0250"
    token w = case T.uncons w of
      Just (c, _) | c /= '0' -> asNumber w
      _ -> Nothing

-- | The folders a held-out number must never appear in. @calibration/@ is
-- the proposed home of the calibration data.
guardedFolders :: [FilePath]
guardedFolders = requiredFolders <> ["config", "calibration"]

-- | The guarded folders every bot repository has: a root without them is
-- not one.
requiredFolders :: [FilePath]
requiredFolders = ["knowledge", "criteria", "prompts"]

-- | The calibration README, which the guard reads even where the
-- calibration folder holds nothing else.
calibrationFile :: FilePath
calibrationFile = "docs/calibration.md"

-- | One held-out number found where the bot learns from it.
data Hit = Hit
  { hitNumber :: Int
  , hitFile :: FilePath
  , hitLine :: Int
  -- ^ 0 for a reference in the file's path itself.
  , hitMatch :: Text
  -- ^ The whole line, trimmed, or the path.
  }
  deriving stock (Eq, Show)

-- | The held-out numbers in what the guard reads of a file: its path, and
-- every reference and bare token of its text.
guardHits :: Set Int -> FilePath -> Text -> [Hit]
guardHits held file text =
  [hit n 0 pathText | n <- nubOrd (refsIn pathText <> pathBareNumbers pathText), Set.member n held]
    <> [ hit n line lineText
       | (line, lineText) <- zip [1 ..] (map T.strip (T.lines text))
       , n <- nubOrd (refsIn lineText <> bareTokensIn lineText held)
       , Set.member n held
       ]
  where
    pathText = T.pack file
    hit n line match = Hit{hitNumber = n, hitFile = file, hitLine = line, hitMatch = match}
    pathBareNumbers = mapMaybe asNumber . T.split (\c -> c == '/' || c == '.' || c == '\\')

-- | Every hit in the files the guard read, each given by its path from the
-- root and its text, ordered by file (a file's own hits keep their order).
guardFiles :: Set Int -> [(FilePath, Text)] -> [Hit]
guardFiles held files = sortOn hitFile (concat [guardHits held path text | (path, text) <- files])

-- | Why a root is not the bot repository, given the 'requiredFolders' it
-- lacks; 'Nothing' when it lacks none.
rootProblem :: FilePath -> [FilePath] -> Maybe Text
rootProblem root missing
  | null missing = Nothing
  | otherwise =
      Just
        ( T.pack root
            <> " has no "
            <> sentenceList [T.pack folder <> "/" | folder <- requiredFolders]
            <> " folders, so it is not the bot repository; pass its root"
        )

-- | The IO around 'rootProblem' and 'guardFiles': check the root, then read
-- every file of the guarded folders and 'calibrationFile', by its path from
-- the root.
guardRoot :: FilePath -> Set Int -> IO (Either Text [Hit])
guardRoot root held = do
  missing <- filterM (fmap not . doesDirectoryExist . (root </>)) requiredFolders
  case rootProblem root missing of
    Just problem -> pure (Left problem)
    Nothing -> do
      folders <- filterM doesDirectoryExist (map (root </>) guardedFolders)
      inFolders <- concat <$> mapM filesUnder folders
      calib <- doesFileExist (root </> calibrationFile)
      files <- forM (inFolders <> [root </> calibrationFile | calib]) $ \path ->
        (makeRelative root path,) <$> TIO.readFile path
      pure (Right (guardFiles held files))

-- | Every file under a folder, at any depth, in name order.
filesUnder :: FilePath -> IO [FilePath]
filesUnder dir = do
  entries <- listDirectory dir
  fmap concat . forM (sort entries) $ \entry -> do
    let path = dir </> entry
    isDir <- doesDirectoryExist path
    if isDir then filesUnder path else pure [path]
