-- | The small pieces every kind of claim shares: finding the delivered
-- commit a claim points into, the addresses a reader can open, whose word a
-- cited page is, reading a range of lines, checking that a name occurs as a
-- word, and keeping the words the model chose for a source from telling the
-- committee how to decide.
module Dfreview.Verify.Claims.Common
  ( verified
  , targetOf
  , blobUrl
  , proposalUrl
  , treeUrl
  , lineLimit
  , lineSlice
  , linesWords
  , fileLinesWords
  , linesAnchor
  , quotedLines
  , quoteText
  , oneLine
  , pageTrust
  , standingAt
  , hasLog
  , buildCommand
  , wholeWordHits
  , quoteSpan
  , jsonPointer
  , scalarText
  , normalizePath
  , ownPath
  , treePath
  , shownSource
  , chosenWords
  ) where

import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isAlphaNum, isSpace)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Dfreview.Config (fundRepo)
import Dfreview.Http (escapedPath)
import Dfreview.Markdown (renderedPath, shownChars, shownFile)
import Dfreview.Pdf (isPdfPath)
import Dfreview.Regex (Regex, matches, regex, regexI)
import Dfreview.Text (lineRange)
import Dfreview.Types.Claim (ClaimInput, Standing (..), Trust (..), VerifiedClaim (..), claimIdOf)
import Dfreview.Types.Milestone (Context (..), Proposal (..), Target (..), contextRepos)
import Dfreview.Types.Sandbox (RunRecord (..))
import Dfreview.Verify.Sources (Facts (..), Sources (..))
import Dfreview.Verify.Trust (fileRef, holdsRef, trustOfUrl)
import Dfreview.Verify.Wording (checkPhrase)
import Dfreview.Workspace (Hit (..))
import System.FilePath (splitDirectories, (</>))
import Text.Read (readMaybe)

-- | A claim code has read and confirmed.
verified :: ClaimInput -> Trust -> Standing -> Text -> Maybe Text -> [Text] -> VerifiedClaim
verified input trust standing summary quote sources =
  VerifiedClaim
    { claimId = claimIdOf input
    , claimInput = input
    , claimTrust = trust
    , claimStanding = standing
    , claimSummary = oneLine summary
    , claimQuote = quote
    , claimSources = sources
    }

-- | The delivered commit a claim names, matched without case.
targetOf :: Facts -> Text -> Maybe Target
targetOf facts repo = find ((== T.toLower repo) . T.toLower . targetRepo) (contextTargets (factsContext facts))

-- | GitHub's page of a file at a commit, with a line range when one is
-- cited. GitHub shows the lines of a file it renders only in its plain view,
-- and a PDF without any.
blobUrl :: Text -> Text -> Text -> Maybe (Int, Int) -> Text
blobUrl repo sha path range =
  "https://github.com/"
    <> repo
    <> "/blob/"
    <> sha
    <> "/"
    <> escapedPath path
    <> maybe "" (\(from, to) -> plainView <> "#" <> linesAnchor from to) shownRange
  where
    plainView = if renderedPath path then "?plain=1" else ""
    shownRange = if isPdfPath path then Nothing else range

-- | GitHub's page of a proposal's file at the commit it was read at, with a
-- line range when one is cited.
proposalUrl :: Proposal -> Maybe (Int, Int) -> Text
proposalUrl proposal = blobUrl fundRepo (proposalCommit proposal) (T.pack (proposalPath proposal))

-- | GitHub's page of a folder at a commit.
treeUrl :: Text -> Text -> Text
treeUrl repo sha = "https://github.com/" <> repo <> "/tree/" <> sha

-- | The lines a claim cites, in words.
linesWords :: Int -> Int -> Text
linesWords from to
  | from == to = "line " <> T.pack (show from)
  | otherwise = "lines " <> T.pack (show from) <> " to " <> T.pack (show to)

-- | The lines of a file a claim cites, in words. GitHub shows no lines of a
-- PDF, so the words say that they are those of its text.
fileLinesWords :: FilePath -> Int -> Int -> Text
fileLinesWords path from to = linesWords from to <> (if isPdfPath (T.pack path) then " of its text" else "")

-- | The lines a claim cites, as GitHub writes them in an address: @L3-L5@.
linesAnchor :: Int -> Int -> Text
linesAnchor from to = "L" <> T.pack (show from) <> "-L" <> T.pack (show to)

-- | The most lines one claim may cite.
lineLimit :: Int
lineLimit = 60

-- | Lines @from@ to @to@ of a text, refusing a range that is not there or
-- is longer than 'lineLimit'.
lineSlice :: Int -> Int -> Text -> Either Text Text
lineSlice from to text
  | from < 1 || to < from = Left ("lines " <> T.pack (show from) <> "-" <> T.pack (show to) <> " are not a range that starts at 1")
  | to - from + 1 > lineLimit = Left ("a claim reads at most " <> T.pack (show lineLimit) <> " lines: cite a shorter range")
  | otherwise = case lineRange from to text of
      Just sliced -> Right sliced
      Nothing -> Left ("lines " <> T.pack (show from) <> "-" <> T.pack (show to) <> " are not in that text")

-- | The text read, cut to what a comment can hold, or 'Nothing' when it is
-- blank.
quoteText :: Text -> Maybe Text
quoteText text
  | T.null (T.strip text) = Nothing
  | otherwise = Just (T.take 1500 text)

-- | The words and the quote of a claim on lines @from@ to @to@ of a text,
-- which has the name a reader knows it by. A range is refused as
-- 'lineSlice' refuses it.
quotedLines :: Int -> Int -> Text -> Text -> Either Text (Text, Maybe Text)
quotedLines from to name text = do
  sliced <- lineSlice from to text
  pure (linesWords from to <> " of " <> name, quoteText sliced)

-- | One line, with runs of white space made single spaces.
oneLine :: Text -> Text
oneLine = T.unwords . T.words

-- | Whose word a cited page is, by the address cited and the one that
-- answered after redirects. It is 'Independent' only when both are a known
-- third party's: a redirect can lead such an address to a page the team
-- writes. A known third party's file is its word only at a ref that GitHub
-- shows its repository holds; at any other, or when GitHub could not be
-- asked, it is just a page.
pageTrust :: Sources -> Facts -> Text -> Text -> IO Trust
pageTrust sources facts cited answered = case (trustOf cited, trustOf answered) of
  (Independent, Independent) -> do
    held <- maybe (pure True) (holdsRef sources) (fileRef answered)
    pure (if held then Independent else Web)
  (Independent, trust) -> pure trust
  (trust, _) -> pure trust
  where
    trustOf = trustOfUrl (factsThirdParties facts) (contextRepos (factsContext facts))

-- | A fact at a delivered commit is observed only when more than the
-- commit's own date shows that it was there by the report's last change.
standingAt :: Target -> Standing
standingAt target = if targetBeforeReport target then Observed else Stated

-- | Whether a run started and its log was kept. The record of any other run
-- has no log, and no result to cite.
hasLog :: RunRecord -> Bool
hasLog = isJust . recordLog

-- | Whether a command is one whose exit 0 alone shows that the code builds.
-- The review's own run of a Cabal project goes on to the tests whatever the
-- build did, but it does not pass when the build failed.
buildCommand :: Text -> Bool
buildCommand command = any (`T.isPrefixOf` plain) ["cargo build --offline", "dpm build", "cabal build"] || plain `elem` nodeBuilds
  where
    afterExport = case T.stripPrefix "export " command of
      Just rest -> case T.breakOn " && " rest of
        (_, after) | not (T.null after) -> T.drop 4 after
        _ -> rest
      Nothing -> command
    plain = case T.breakOn " && " afterExport of
      (before, rest)
        | not (T.null rest), "cd '" `T.isPrefixOf` before -> T.drop 4 rest
        | otherwise -> afterExport

-- | A Node project's build as a run's record shows it, from the
-- repository's own run or as a script that the model asked for. It is the
-- whole command: tests that run after the build have an exit of their own.
nodeBuilds :: [Text]
nodeBuilds = [manager <> " run " <> script | manager <- ["npm", "corepack pnpm", "corepack yarn"], script <- ["build", "'build'"]]

-- | The hits that hold the name as a whole word: not joined to another
-- letter, digit or underscore.
wholeWordHits :: Text -> [Hit] -> [Hit]
wholeWordHits name = filter holds
  where
    holds hit = matches (regexI ("(?<![A-Za-z0-9_])" <> escapeRegex name <> "(?![A-Za-z0-9_])")) (hitText hit)

escapeRegex :: Text -> Text
escapeRegex = T.concatMap (\c -> if isAlphaNum c then T.singleton c else "\\" <> T.singleton c)

-- | The text of a page between the first and last words of a quote, with
-- white space collapsed for the comparison and the page's own characters
-- kept in the answer.
quoteSpan :: Text -> Text -> Maybe Text
quoteSpan quote page = do
  let (collapsedPage, positions) = collapse page
      (collapsedQuote, _) = collapse (T.strip quote)
  start <- findIndex collapsedQuote collapsedPage
  first <- listToMaybe (drop start positions)
  lastOne <- listToMaybe (drop (start + T.length collapsedQuote - 1) positions)
  if lastOne < first then Nothing else Just (T.take (lastOne - first + 1) (T.drop first page))

-- | A text with each run of white space made one space, and the position in
-- the original text of each character kept.
collapse :: Text -> (Text, [Int])
collapse text = (T.pack characters, positions)
  where
    (characters, positions) = go 0 (T.unpack text)
    go _ [] = ([], [])
    go at word@(c : cs)
      | isSpace c =
          let (spaces, rest) = span isSpace word
              (restCharacters, restPositions) = go (at + length spaces) rest
           in (' ' : restCharacters, at : restPositions)
      | otherwise =
          let (restCharacters, restPositions) = go (at + 1) cs
           in (c : restCharacters, at : restPositions)

findIndex :: Text -> Text -> Maybe Int
findIndex needle haystack
  | T.null needle = Nothing
  | otherwise = case T.breakOn needle haystack of
      (_, rest) | T.null rest -> Nothing
      (before, _) -> Just (T.length before)

-- | The value a JSON pointer names, if it names one. An empty pointer names
-- the whole answer.
jsonPointer :: Text -> Value -> Maybe Value
jsonPointer pointer value
  | T.null pointer = Just value
  | not ("/" `T.isPrefixOf` pointer) = Nothing
  | otherwise = go (T.splitOn "/" (T.drop 1 pointer)) value
  where
    go [] current = Just current
    go (raw : rest) current = do
      token <- unescape raw
      next <- case current of
        Object object -> KeyMap.lookup (Key.fromText token) object
        Array array -> do
          index <- readMaybe (T.unpack token)
          array V.!? index
        _ -> Nothing
      go rest next
    unescape = Just . T.replace "~0" "~" . T.replace "~1" "/"

-- | A JSON string, number or boolean as the text a comment shows.
scalarText :: Value -> Maybe Text
scalarText = \case
  String text -> Just text
  Number number -> Just (dropPointZero (T.pack (show number)))
  Bool value -> Just (if value then "true" else "false")
  _ -> Nothing

dropPointZero :: Text -> Text
dropPointZero shown = fromMaybe shown (T.stripSuffix ".0" shown)

-- | A path inside a delivered tree, without a leading @./@ or a trailing
-- slash; 'Nothing' for the root and for a path that steps back up.
normalizePath :: FilePath -> Maybe FilePath
normalizePath given
  | "/" `T.isPrefixOf` text = Nothing
  | elem ".." (T.splitOn "/" text) = Nothing
  | null plain || plain == "." = Nothing
  | otherwise = Just plain
  where
    text = T.pack given
    withoutDots = stripDots text
    plain = T.unpack (T.dropWhileEnd (== '/') withoutDots)
    stripDots value = maybe value stripDots (T.stripPrefix "./" value)

-- | The path of a file or folder in a tree of these files, for its path as
-- a reader sees it, or 'Nothing' when nothing in the tree looks like it. A
-- name can hold a character that shows nothing, such as the variation
-- selector after an emoji, and the model reads it without ('shownChars'). A
-- path that is in the tree comes before one that only looks like it.
ownPath :: [FilePath] -> FilePath -> Maybe FilePath
ownPath files path
  | path `elem` paths = Just path
  | otherwise = find ((== shown path) . shown) paths
  where
    -- each file, after the folders it lies in
    paths = concatMap (scanl1 (</>) . splitDirectories) files
    shown = shownChars . T.pack

-- | 'ownPath' in a delivered repository, for reading a file. A path that
-- nothing in the tree looks like stays as it is.
treePath :: Sources -> Text -> FilePath -> FilePath
treePath sources repo path = fromMaybe path ((`ownPath` path) =<< sourceFiles sources repo)

-- | A file of a delivered repository as GitHub shows it ('shownFile'), a PDF
-- by the words of its pages, or why it cannot be read. It is looked for by
-- the path that the model reads ('treePath').
shownSource :: Sources -> Text -> FilePath -> IO (Either Text Text)
shownSource sources repo path = fmap (shownFile (T.pack own)) <$> sourceFile sources repo own
  where
    own = treePath sources repo path

-- | Whether words the model chose, such as what an absence names, may stand
-- among a claim's sources, where the comment shows them. They are no
-- sentence, so words with a blank are held only to the checks on deciding
-- ('checkPhrase'); a name holds none and is left as it is, as it is
-- between backquotes.
chosenWords :: Text -> Either Text ()
chosenWords text
  | matches blank text, Left why <- checkPhrase text = Left ("the comment shows these words among its sources, and " <> why <> ": name something else, or leave the claim out")
  | otherwise = Right ()

-- | A blank as the patterns of those checks read one. A line separator, a
-- paragraph separator and a next-line character are blanks to them, though
-- not to 'isSpace'.
blank :: Regex
blank = regex "\\s"
