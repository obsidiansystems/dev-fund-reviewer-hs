-- | MS-NAMES: the environment variables the delivery report and a
-- repository's README tell users to set, against the code at the delivered
-- commit, and the names the delivered tests need, against the report and
-- the README. The extraction is pure; the check reads the README and
-- searches the delivered files.
module Dfreview.Checks.Names (settingNames, assignedNames, holdsWord, firstReads, undocumented, namesVerdict, unreadVerdict, nameChecks) where

import Control.Monad (foldM)
import Data.List (find, inits, isPrefixOf, nub, partition, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, maybeToList)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.Paths (givesSettings, isCodePath, isReadme)
import Dfreview.Checks.TestReads (envNames, testSkips, testsVerdict, toolchain)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Markdown (Row (..), Table (..), codeSpans, ownText, tables)
import Dfreview.Regex (Regex, allCaptures, literal, matches, regex, regexI)
import Dfreview.Text (plural, sentenceList)
import Dfreview.Types.Check (Check (..), Status (..), foldedDetail)
import Dfreview.Types.Milestone (Context (..), ReportComment (..), Target (..))
import Dfreview.Workspace (workspaceFiles, workspaceRead)

-- | The environment variable names a README tells users to set: those it
-- gives a value or exports ('assignedNames'), and a name alone in a code
-- span elsewhere. Names every program or its toolchain sets or reads by
-- itself, and words that only look like names, are left out.
settingNames :: Text -> [Text]
settingNames text = orderedUnique (assignedNames text <> filter accepted (spanNames text))

-- | The environment variable names a text gives a value or exports, in
-- code blocks and spans, and the first column of a table about variables.
-- A delivery report is read for these alone, since its code spans also
-- name constants and error codes.
assignedNames :: Text -> [Text]
assignedNames text = orderedUnique (filter accepted (assignments lines' <> tableNames lines'))
  where
    lines' = foldr glue [] (T.splitOn "\n" text)
    -- a line that ends in a backslash goes on with the next, as in a shell,
    -- unless the next one opens or closes a code block
    glue line (next : rest)
      | Just start <- T.stripSuffix "\\" line, not (isFence next) = start <> " " <> next : rest
    glue line rest = line : rest

-- | Names in @export NAME=@ and @NAME=value@ lines, and in an @export@ of
-- names without values: everywhere in a code block, and in code spans
-- outside one.
assignments :: [Text] -> [Text]
assignments = snd . foldl' step (False, [])
  where
    step (inFence, names) line
      | isFence line = (not inFence, names)
      | inFence = (inFence, names <> namesIn line)
      | otherwise = (inFence, names <> concatMap namesIn (spans line))
    namesIn piece = [name | (name : _) <- allCaptures assignmentRe piece] <> [name | (exported : _) <- allCaptures exportRe piece, name <- T.words exported]
    spans line = concat (allCaptures spanRe line)

isFence :: Text -> Bool
isFence line =
  let trimmed = T.stripStart line
   in "```" `T.isPrefixOf` trimmed || "~~~" `T.isPrefixOf` trimmed

assignmentRe :: Regex
assignmentRe = regex "(?:^|[\\s;(])(?:export\\s+|set\\s+|\\$env:)?([A-Z][A-Z0-9_]*[A-Z0-9])="

-- | The names an @export@ gives without values, as @export LEDGER_URL PORT@
-- does.
exportRe :: Regex
exportRe = regex "(?:^|[\\s;(])export((?:\\s+[A-Z][A-Z0-9_]*[A-Z0-9](?![\\w=]))+)"

-- | Names that a code span holds alone, outside tables, shaped as a setting
-- is: capitals and digits joined by underscores, such as
-- @CANTON_TEST_ENDPOINT@, or a single word in capitals, such as @PARTY@,
-- where a list gives it between two names of that shape. A table names
-- settings only when it is about them.
spanNames :: Text -> [Text]
spanNames text = [name | (line, name) <- codeSpans text, line `notElem` rowLines, matches settingShape name || name `elem` listed]
  where
    rowLines = concat [tableLine table : map rowLine (tableRows table) | table <- tables text]
    listed = concat (allCaptures listedWord text)

settingShape :: Regex
settingShape = regex "^[A-Z][A-Z0-9]*(?:_[A-Z0-9]+)+$"

-- | A single word in capitals in a code span, with a name shaped as a
-- setting in the code spans right before and after it, the three parted
-- by a slash or a comma.
listedWord :: Regex
listedWord = regex "`[A-Z][A-Z0-9]*(?:_[A-Z0-9]+)+`\\s*[/,]\\s*`([A-Z][A-Z0-9]*)`(?=\\s*[/,]\\s*`[A-Z][A-Z0-9]*(?:_[A-Z0-9]+)+`)"

spanRe :: Regex
spanRe = regex "`([^`\\n]+)`"

-- | The first column of each row of a table whose header mentions variables
-- or the environment.
tableNames :: [Text] -> [Text]
tableNames = go
  where
    go (header : separator : rest)
      | isRow header
      , isSeparator separator =
          let rows = takeWhile isRow rest
              names = if headerWanted header then concatMap firstCellNames rows else []
           in names <> go (dropWhile isRow rest)
    go (_ : rest) = go rest
    go [] = []

isRow :: Text -> Bool
isRow line = "|" `T.isPrefixOf` T.stripStart line

isSeparator :: Text -> Bool
isSeparator line = "-" `T.isInfixOf` line && T.all (`elem` ("-:| \t" :: String)) line

headerWanted :: Text -> Bool
headerWanted header = any (matches (regexI "\\b(variable|env)")) (cells header)

-- | The names in the first cell of a row: one, or several parted by commas
-- or each in a code span of its own. A cell that holds other words gives
-- none.
firstCellNames :: Text -> [Text]
firstCellNames row =
  case cells row of
    (cell : _) ->
      let names = filter (not . T.null) (map (T.dropAround (\c -> c `elem` ("* \t" :: String))) (T.split (\c -> c `elem` (",`" :: String)) cell))
       in if all validName names then names else []
    [] -> []

cells :: Text -> [Text]
cells = filter (not . T.null) . map T.strip . T.splitOn "|"

validName :: Text -> Bool
validName name = matches (regex "^[A-Z][A-Z0-9_]*$") name

accepted :: Text -> Bool
accepted name =
  validName name
    && T.length name >= 3
    && Set.notMember name commonNames
    && Set.notMember name docWords

commonNames :: Set Text
commonNames =
  Set.fromList
    [ "PATH"
    , "HOME"
    , "USER"
    , "LOGNAME"
    , "SHELL"
    , "PWD"
    , "OLDPWD"
    , "TERM"
    , "LANG"
    , "LANGUAGE"
    , "LC_ALL"
    , "TMPDIR"
    , "TMP"
    , "TEMP"
    , "HOSTNAME"
    , "UID"
    , "GID"
    , "PAGER"
    , "EDITOR"
    , "NAME"
    , "VERSION"
    , "CI"
    , "GITHUB_TOKEN"
    , "GH_TOKEN"
    , "DOCKER_HOST"
    , "NODE_ENV"
    , "NODE_OPTIONS"
    , "RUST_LOG"
    , "RUST_BACKTRACE"
    , "OUT_DIR"
    , "JAVA_HOME"
    , "JAVA_OPTS"
    , "HTTP_PROXY"
    , "HTTPS_PROXY"
    , "NO_PROXY"
    , "GOPATH"
    , "GOFLAGS"
    ]

-- | Words in capitals that are not environment variables.
docWords :: Set Text
docWords =
  Set.fromList
    [ "README"
    , "API"
    , "JSON"
    , "HTTP"
    , "HTTPS"
    , "DAML"
    , "URL"
    , "URI"
    , "SDK"
    , "CLI"
    , "ID"
    , "US"
    , "CC"
    , "CIP"
    , "NFT"
    , "TVL"
    , "SQL"
    , "HTML"
    , "CSS"
    , "YAML"
    , "TOML"
    , "LICENSE"
    , "OS"
    , "CPU"
    , "RAM"
    , "SSH"
    , "TLS"
    , "SSL"
    , "GMT"
    , "UTC"
    , "AM"
    , "PM"
    ]

orderedUnique :: [Text] -> [Text]
orderedUnique = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | MS-NAMES of each delivered repository: the settings its root README
-- names, and the names its tests skip or stop early without that neither
-- the README nor the delivery report gives. Then the settings the
-- report gives a value, against the code of every delivered repository.
-- The report's check is left out when the code of a delivered repository
-- was not read, as the names may be there, and it is marked when a commit
-- it read is a guess.
nameChecks :: CheckInput -> IO [Check]
nameChecks input = do
  perRepo <- mapM oneTarget readTargets
  pure (concatMap fst perRepo <> reportCheck (map snd perRepo))
  where
    rules = inputRules input
    context = inputContext input
    workspace = inputWorkspace input
    report = T.intercalate "\n\n" [ownText (reportBody comment) | comment <- contextDelivery context]
    asked = filter (not . matches toolchain) (assignedNames report)
    (readTargets, unreadTargets) = partition (isJust . workspaceFiles workspace . targetRepo) (contextTargets context)
    oneTarget target = do
      let repo = targetRepo target
          code = filter isCodePath (fromMaybe [] (workspaceFiles workspace repo))
      readme <- readmeOf repo
      let names = maybe [] (settingNames . snd) readme
      settings <- firstReads (workspaceRead workspace repo) code names
      hits <- firstReads (workspaceRead workspace repo) code asked
      skips <- testSkips workspace repo
      let unread = [name | (name, Nothing) <- settings]
      envReads <- if null unread then pure [] else concat <$> mapM (fmap (maybe [] (filter (not . matches toolchain) . envNames)) . workspaceRead workspace repo) code
      let needed (name, _, _) = undocumented (report : maybeToList (snd <$> readme)) (names <> asked) name
          readmeChecks = case readme of
            Just (path, text) | not (null unread) -> unreadVerdict rules target path text envReads settings
            _ -> namesVerdict rules repo "README" [(name, T.pack <$> path) | (name, path) <- settings]
          checks = readmeChecks <> testsVerdict rules target (filter needed skips)
      pure (checks, [(name, (\path -> T.pack path <> " of " <> repo) <$> found) | (name, found) <- hits])
    reportCheck hits
      | null readTargets || not (null unreadTargets) || not (null (inputUnresolved input)) = []
      | otherwise = [c{checkAtGuess = any targetGuessed readTargets} | c <- namesVerdict rules "Delivery report" "delivery report" [(name, listToMaybe [place | found <- hits, Just (Just place) <- [lookup name found]]) | name <- asked]]
    readmeOf repo = case workspaceFiles workspace repo >>= find isReadme of
      Nothing -> pure Nothing
      Just path -> fmap (path,) <$> workspaceRead workspace repo path

-- | Each name with the first of the files that holds it as a whole word,
-- a file that is no test before a test, which may hold it only to check it,
-- with the files that give the code its settings last ('givesSettings'),
-- and of those a file under @.github@ last of all: a workflow, a compose
-- file or a Dockerfile names a setting to set it, to pass it on or in a
-- comment, not to read it, and a workflow often names it only in a
-- comment. A file that reads a longer name ending in an underscore and
-- the name, as @CANTON_TEST_CLIENT_ID@ ends in @CLIENT_ID@, and not the
-- name itself, writes the name short, as a test's skip message does, and
-- is passed over. A file is read once for all the names.
firstReads :: (FilePath -> IO (Maybe Text)) -> [FilePath] -> [Text] -> IO [(Text, Maybe FilePath)]
firstReads readPath paths names = do
  found <- foldM readOne Map.empty (sortOn (\path -> (givesSettings path, ".github/" `isPrefixOf` path, matches (regexI "\\btests?/|\\.test\\.|_test\\.|\\.spec\\.") (T.pack path))) paths)
  pure [(name, Map.lookup name found) | name <- names]
  where
    readers = [(name, holdsWord name) | name <- names]
    readOne found path
      | Map.size found == length names = pure found
      | otherwise = do
          text <- readPath path
          pure (Map.union found (Map.fromList [(name, path) | Just content <- [text], let fileReads = envNames content, (name, holds) <- readers, Map.notMember name found, holds content, not (writesShort fileReads name)]))

-- | Whether a file that reads these names from the environment writes a
-- name short: it reads a longer one that ends in an underscore and the
-- name, and not the name itself.
writesShort :: [Text] -> Text -> Bool
writesShort fileReads name = name `notElem` fileReads && any (("_" <> name) `T.isSuffixOf`) fileReads

-- | Whether a text holds a name as a whole word, case and all: @BSC_RPC@
-- is not in @SOON_BSC_RPC@.
holdsWord :: Text -> Text -> Bool
holdsWord name = matches (regex ("\\b" <> literal name <> "\\b"))

-- | Whether a name a delivered test needs is one the docs do not give: no
-- text of theirs holds it as a whole word, and it does not end in a name
-- they ask for, as @CANTON_TEST_PARTY@ ends in @PARTY@, which the check of
-- the docs' names covers.
undocumented :: [Text] -> [Text] -> Text -> Bool
undocumented texts asked name =
  accepted name
    && not (any (holdsWord name) texts)
    && not (any (\given -> ("_" <> given) `T.isSuffixOf` name) asked)

-- | The check of the settings a text tells users to set, given each with
-- the file of the delivered code that holds it, under a subject and the
-- text's name. A text that names no settings gives no check.
namesVerdict :: Rules -> Text -> Text -> [(Text, Maybe Text)] -> [Check]
namesVerdict rules subject source settings
  | null settings = []
  | null notRead =
      [check rules "MS-NAMES" Pass subject (readByCode ("The " <> source <> "'s") [(name, place) | (name, Just place) <- settings])]
  | otherwise =
      [check rules "MS-NAMES" Fail subject ("The " <> source <> " tells users to set " <> sentenceList notRead <> ", which the delivered code does not name.")]
  where
    notRead = [name | (name, Nothing) <- settings]

-- | The sentence that settings are read by the code, given whose they are
-- and each with the file that holds it, no longer than a fold shows of a
-- check's detail ('foldedDetail'): the names by the file that holds them;
-- where that is longer, the names of the files that hold fewest and the
-- count of the others in the file that holds most, so that a reader who
-- knows the names can tell where each one is; where that is longer too,
-- the counts in more of the files that hold most; and where even the
-- counts in all the files are, the count of files.
readByCode :: Text -> [(Text, Text)] -> Text
readByCode whose found = fromMaybe inFiles (find ((<= foldedDetail) . T.length) (map counting (inits most)))
  where
    files = nub (map snd found)
    namesIn file = [name | (name, place) <- found, place == file]
    most = sortOn (Down . length . namesIn) files
    lead = whose <> " settings are read by the code"
    -- the sentence with the names by the file that holds them, but for
    -- the files given, whose names it counts at its end
    counting counted = lead <> ": " <> T.intercalate "; " (named <> [others | not (null counted)]) <> "."
      where
        named = [sentenceList (namesIn file) <> " in " <> file | file <- files, file `notElem` counted]
        others = (if null named then "" else "the other ") <> sentenceList [T.pack (show (length (namesIn file))) <> " in " <> file | file <- counted]
    inFiles = lead <> ", in " <> plural (length files) "file" <> "."

-- | The checks of the settings a README tells users to set when the
-- delivered code does not name some of them, given the README's path and
-- text, the names the code reads from the environment, and each setting
-- with the first file of the code that holds it. The finding names the
-- README's first line that holds each unread one. Where the code reads each
-- of them with one prefix, as @CANTON_TEST_PARTY@ for @PARTY@, it names
-- that prefix; otherwise it names up to three names the code reads that
-- end in an underscore and one of them, and how many more there are. The
-- other settings pass beside it with the files that hold them
-- ('readByCode'), so that a reader can see a hit in a comment.
unreadVerdict :: Rules -> Target -> FilePath -> Text -> [Text] -> [(Text, Maybe FilePath)] -> [Check]
unreadVerdict rules target path text envReads settings =
  finding{checkUrl = Just url}
    : [check rules "MS-NAMES" Pass (targetRepo target <> ": README settings the code reads") (readByCode "The README's other" found) | not (null found)]
  where
    unread = [name | (name, Nothing) <- settings]
    found = [(name, T.pack place) | (name, Just place) <- settings]
    holds = map holdsWord unread
    line = listToMaybe [n | (n, row) <- zip [1 :: Int ..] (T.lines text), any ($ row) holds]
    -- the README's first line that holds each unread name
    lineOf = [listToMaybe [n | (n, row) <- zip [1 :: Int ..] (T.lines text), has row] | has <- holds]
    longer name = filter (("_" <> name) `T.isSuffixOf`) envReads
    instead = nub (concatMap longer unread)
    -- the prefix with which the code reads every unread name, from the
    -- names it reads in place of the first
    prefix = find (\candidate -> all ((`elem` envReads) . (candidate <>)) unread) [T.dropEnd (T.length name) long | name <- take 1 unread, long <- longer name]
    url = "https://github.com/" <> targetRepo target <> "/blob/" <> targetSha target <> "/" <> T.pack path <> maybe "" (("#L" <>) . T.pack . show) line
    finding = check rules "MS-NAMES" Fail (targetRepo target) detail
    detail = T.pack path <> told <> readInstead
    -- the one line that holds every unread name, or the line of each
    told = case nub lineOf of
      [one] -> maybe "" ((" line " <>) . T.pack . show) one <> " tells users to set " <> sentenceList unread
      _ -> " tells users to set " <> sentenceList [name <> maybe "" (\n -> " (line " <> T.pack (show n) <> ")") at | (name, at) <- zip unread lineOf]
    readInstead = case prefix of
      Just shared -> ", which the delivered code reads with the prefix " <> shared <> " that the README leaves out."
      Nothing -> ", which the delivered code does not name" <> (if null instead then "." else "; it reads " <> sentenceList (take 3 instead <> [T.pack (show (length instead - 3)) <> " more" | length instead > 3]) <> ".")
