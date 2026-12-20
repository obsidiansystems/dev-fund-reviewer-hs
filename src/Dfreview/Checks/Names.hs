-- | MS-NAMES: the environment variables a repository's README tells users to
-- set, against the code at the delivered commit. The extraction is pure; the
-- check reads the README and searches the delivered files.
module Dfreview.Checks.Names (settingNames, holdsWord, firstReads, nameChecks) where

import Control.Monad (foldM)
import Data.List (find, isPrefixOf, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.Paths (givesSettings, isCodePath, isReadme)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Markdown (Row (..), Table (..), codeSpans, tables)
import Dfreview.Regex (Regex, allCaptures, literal, matches, regex, regexI)
import Dfreview.Text (sentenceList)
import Dfreview.Types.Check (Check (..), Status (..))
import Dfreview.Types.Milestone (Context (..), Target (..))
import Dfreview.Workspace (workspaceFiles, workspaceRead)

-- | The environment variable names a README tells users to set: assignments
-- in code blocks and spans, the first column of a table about variables,
-- and a name alone in a code span elsewhere. Names every program or its
-- toolchain sets or reads by itself, and words that only look like names,
-- are left out.
settingNames :: Text -> [Text]
settingNames text = orderedUnique (filter accepted (assignments lines' <> tableNames lines' <> spanNames text))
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

-- | MS-NAMES of each delivered repository that has a root README which
-- names settings.
nameChecks :: CheckInput -> IO [Check]
nameChecks input = concat <$> mapM oneTarget (contextTargets (inputContext input))
  where
    workspace = inputWorkspace input
    oneTarget target = do
      let repo = targetRepo target
          code = filter isCodePath (fromMaybe [] (workspaceFiles workspace repo))
      names <- maybe [] settingNames <$> readmeOf repo
      namesVerdict (inputRules input) repo <$> firstReads (workspaceRead workspace repo) code names
    readmeOf repo = case workspaceFiles workspace repo >>= find isReadme of
      Nothing -> pure Nothing
      Just readme -> workspaceRead workspace repo readme

-- | Each name with the first of the files that holds it as a whole word,
-- a file that is no test before a test, which may hold it only to check it,
-- with the files that give the code its settings last ('givesSettings'),
-- and of those a file under @.github@ last of all: a workflow, a compose
-- file or a Dockerfile names a setting to set it, to pass it on or in a
-- comment, not to read it, and a workflow often names it only in a
-- comment. A file is read once for all the names.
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
          pure (Map.union found (Map.fromList [(name, path) | Just content <- [text], (name, holds) <- readers, Map.notMember name found, holds content]))

-- | Whether a text holds a name as a whole word, case and all: @BSC_RPC@
-- is not in @SOON_BSC_RPC@.
holdsWord :: Text -> Text -> Bool
holdsWord name = matches (regex ("\\b" <> literal name <> "\\b"))

-- | The check for one repository, given each setting its README names and
-- the first source file that holds it. A README that names no settings
-- gives no check.
namesVerdict :: Rules -> Text -> [(Text, Maybe FilePath)] -> [Check]
namesVerdict rules repo settings
  | null settings = []
  | null notRead =
      [check rules "MS-NAMES" Pass repo ("The README's settings are read by the code: " <> sentenceList [name <> " in " <> T.pack path | (name, Just path) <- settings] <> ".")]
  | otherwise =
      [check rules "MS-NAMES" Fail repo ("The README tells users to set " <> sentenceList notRead <> ", which the delivered code does not read.")]
  where
    notRead = [name | (name, Nothing) <- settings]
