-- | The held-out guard: no issue of the draw's guard list may appear in
-- the folders the bot learns from (@prompts@, @knowledge@, @criteria@,
-- @config@ and @calibration@). The pure part finds every reference form
-- the scanner knows, and every bare number equal to a held-out one, so a
-- data file keyed some other way still fails the guard; the IO part walks
-- the guarded folders and reads every file (eval/METHOD.md section 8).
module Dfreview.Eval.Guard
  ( -- * Finding references
    refsIn
  , bareTokensIn

    -- * The guard
  , guardedFolders
  , calibrationFile
  , Hit (..)
  , guardHits
  , guardRoot
  ) where

import Control.Monad (forM)
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.List (nub, sort, sortOn)
import Data.Maybe (mapMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))

-- | Every Fund issue number a text refers to, each once, in number order.
-- The forms the scanner knows: @#N@ with an optional repo before the mark,
-- a range between two marks; @.../issues/N@ and @.../pull/N@ in an
-- address; and the words @issue N@ and @issues N, M and K@.
refsIn :: Text -> [Int]
refsIn text = sort (nub (hashRefs <> secondHashNumbers text <> pathRefs <> wordRefs))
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

-- | The number after a second @#@ on a line that already had one:
-- @PR #78 — #468@ reads both.
secondHashNumbers :: Text -> [Int]
secondHashNumbers = mapMaybe (asNumber . T.takeWhile isDigit . T.drop 1 . snd . T.breakOn "#") . T.lines

-- | An @issues/N@ or @pull/N@ reference: read every slash-separated tail
-- of the text, so the folders before @issues/12.md@ do not hide it.
pathNumbers :: Text -> [Int]
pathNumbers text = concatMap inTail (tails text)
  where
    tails t =
      t : case T.breakOn "/" t of
        (_, rest)
          | T.null rest -> []
          | otherwise -> tails (T.drop 1 rest)
    inTail t = case [w | w <- ["issues", "pulls", "pull"], w `T.isPrefixOf` t] of
      [] -> []
      (w : _) -> maybeToList (asNumber (T.takeWhile isDigit (T.drop (T.length w + 1) t)))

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
        let after = T.drop 5 rest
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
            Nothing -> ([], rest)
            Just n | T.length digits >= 3 -> (n : moreAfter rest, rest)
            _ -> ([], rest)
      where
        moreAfter rest =
          let rest' = dropJoiner rest
           in if beginsNumber rest' then fst (numberList rest') else []
        dropJoiner u =
          let u' = T.dropWhile (\c -> isSpace c || c `elem` (",;&" :: String)) u
           in case T.stripPrefix "and " u' of
                Just v -> T.dropWhile isSpace v
                Nothing -> case T.stripPrefix "to " u' of
                  Just v -> T.dropWhile isSpace v
                  Nothing -> u'

-- | A positive number, or 'Nothing' when the digits do not name one.
asNumber :: Text -> Maybe Int
asNumber digits
  | T.null digits || not (T.all isDigit digits) = Nothing
  | otherwise = case reads (T.unpack digits) of
      [(n, "")] -> Just n
      _ -> Nothing

-- | Every bare occurrence of one of the numbers: a @[1-9]\d*@ with no
-- letter or digit next to it, and not the part after a decimal point.
-- Percent escapes (@%7C@) separate what they join, as they separate the
-- parts of a board address.
bareTokensIn :: Text -> [Int] -> [Int]
bareTokensIn text numbers = Set.toList (Set.fromList [n | n <- tokens text, n `elem` numbers])
  where
    tokens t = map readOf (splitOnAny separators (T.unpack (T.replace "%7C" " " (T.replace "%7c" " " t))))
    separators :: String
    separators = " \t\n\r(),;\"|/#:?=&[]{}*+!@$%^<>~`'-"
    splitOnAny cs s = case break (`elem` cs) s of
      (w, []) -> [w]
      (w, _ : rest) -> w : splitOnAny cs rest
    readOf ('0' : _) = -1
    readOf w
      | not (null w) && all isDigit w = read w :: Int
      | otherwise = -1

-- | The folders a held-out number must never appear in. @calibration/@ is
-- the proposed home of the calibration data.
guardedFolders :: [FilePath]
guardedFolders = ["knowledge", "criteria", "prompts", "config", "calibration"]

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
guardHits :: Set.Set Int -> FilePath -> Text -> [Hit]
guardHits held file text =
  [hit n 0 pathText | n <- nub (refsIn pathText <> pathBareNumbers pathText), Set.member n held]
    <> [ hit n line lineText
       | (line, lineText) <- zip [1 ..] (map T.strip (T.lines text))
       , n <- nub (refsIn lineText <> bareTokensIn lineText (Set.toList held))
       , Set.member n held
       ]
  where
    pathText = T.pack file
    hit n line match = Hit{hitNumber = n, hitFile = file, hitLine = line, hitMatch = match}
    pathBareNumbers = mapMaybeNumber . T.split (\c -> c == '/' || c == '.' || c == '\\')
    mapMaybeNumber = foldr (\part acc -> maybe acc (: acc) (asNumber part)) []

-- | Walk the guarded folders of a root, read every text file, and return
-- every hit, in file order. The guard must read something: a root without
-- @knowledge/@, @criteria/@ and @prompts/@ is not the bot repository.
guardRoot :: FilePath -> Set.Set Int -> IO (Either Text [Hit])
guardRoot root held = do
  there <- mapM (doesDirectoryExist . (root </>)) (take 3 guardedFolders)
  if not (and there)
    then
      pure
        ( Left
            ( T.pack root
                <> " has no knowledge/, criteria/ and prompts/ folders, so it is not the bot repository; pass its root"
            )
        )
    else do
      files <- fmap concat . forM guardedFolders $ \folder -> do
        let dir = root </> folder
        exists <- doesDirectoryExist dir
        if exists then walk dir else pure []
      calib <- doesFileExist (root </> calibrationFile)
      hits <- fmap concat . forM (files <> [root </> calibrationFile | calib]) $ \path -> do
        fileText <- TIO.readFile path
        pure (guardHits held (relOf path) fileText)
      pure (Right (sortOn hitFile hits))
  where
    walk dir = do
      entries <- listDirectory dir
      fmap concat . forM (sort entries) $ \entry -> do
        let path = dir </> entry
        isDir <- doesDirectoryExist path
        if isDir then walk path else pure [path]
    relOf path =
      let base = case reverse root of
            ('/' : prefix) -> reverse prefix
            _ -> root
          suffix = drop (length base + 1) path
       in if length path > length base then suffix else path
