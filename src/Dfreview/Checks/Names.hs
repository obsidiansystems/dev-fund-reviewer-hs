-- | MS-NAMES: the environment variables the delivery report and a
-- repository's README tell users to set, against the code at the delivered
-- commit, and the names the delivered tests need, against the report and
-- the README. A README names constants and error codes alone in code spans
-- too, so such a name counts only where the README tells its reader to set
-- it or the code uses it as a setting. The extraction is pure; the check
-- reads the README and searches the delivered files.
module Dfreview.Checks.Names
  ( Readme (..)
  , settingNames
  , settingsRead
  , assignedNames
  , holdsWord
  , usesAsSetting
  , firstReads
  , undocumented
  , namesVerdict
  , reportVerdict
  , unreadVerdict
  , nameChecks
  ) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (find, inits, sort, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, listToMaybe, maybeToList)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..), allTreesRead, deliveredTrees, fileUrl, markGuess, reportText, targetUrl)
import Dfreview.Checks.Paths (containerFile, examplePath, isCodePath, isReadme, testPath)
import Dfreview.Checks.TestReads (Skip (..), envNames, projectNames, skippingTests, testsVerdict, variableName)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Markdown (codeSpans, tableRowLines, tables)
import Dfreview.Regex (Regex, allCaptures, capture, filledGroups, literal, matches, regex, regexI, replaceAll)
import Dfreview.Spec.Page (Item (..), Line (..), Page, classify, leadOf, lineAt, lineCount, pageOf)
import Dfreview.Text (firstWithin, isFence, joinedLines, plural, sentenceList)
import Dfreview.Types.Check (Check (..), Status (..), foldedDetail)
import Dfreview.Types.Milestone (Context (..), ReportComment (..), Target (..))
import Dfreview.Workspace (workspaceRead)

-- | The root README of a delivered repository.
data Readme = Readme
  { readmePath :: FilePath
  , readmeText :: Text
  }

-- | The environment variable names a README tells users to set, given the
-- texts of the code and the names that the code reads from the environment:
-- those the README gives a value or exports ('assignedNames'), and those
-- alone in a code span elsewhere that it tells its reader to set
-- ('toldToSet'), that open the items of a list about variables ('listNames')
-- or that the code uses as settings. Names every program or its toolchain
-- sets or reads by itself, and words that only look like names, are left out.
settingNames :: [Text] -> [Text] -> Text -> [Text]
settingNames code envReads text = projectNames (nubOrd (assignedNames text <> filter counts (spanNames text)))
  where
    counts name = accepted name && (name `elem` listed || toldToSet text name || usedInCode name)
    listed = listNames (pageOf text)
    -- whether a file that holds a name uses it as a setting, or the code
    -- reads from the environment that name or a longer one that ends in it
    usedInCode name =
      -- the quick search for the name spares most files the slower patterns
      any (usesAsSetting name) (filter (holdsWord name) code)
        || any (\found -> found == name || found `extends` name) envReads

-- | The settings that the text of a program reads from the environment, each
-- once: those named where it reads them, and then those that it hands to a
-- function or a map with env in its name ('handedToEnv'). Names it only
-- writes ('envWrite') and names every program or its toolchain sets or reads
-- by itself are left out.
settingsRead :: Text -> [Text]
settingsRead text = nubOrd (filter accepted (projectNames (envNames withoutWrites <> filledGroups handedToEnv withoutWrites)))
  where
    withoutWrites = replaceAll envWrite "" text

-- | A name that a program hands to a function or a map that has env in its
-- name, such as @requireEnv('LEDGER_URL')@, @sys.env.get("LEDGER_URL")@,
-- @dotenvy::var("LEDGER_URL")@ or @lookupEnv "LEDGER_URL"@. An envelope has
-- none, nor has @tokenValue@, where the letters stand in two words.
handedToEnv :: Regex
handedToEnv = regex ("\\b\\w*(?:[eE]nv(?!elope)|ENV)\\w*(?:\\.get(?:OrElse)?|::var)?" <> givenName)

-- | A place where a program gives a variable a value or takes it away, for
-- itself or for a program that it starts: who runs it need not set that one.
envWrite :: Regex
envWrite =
  regex . T.intercalate "|" $
    [ -- process.env.NAME = url, os.environ["NAME"] = url
      variable <> "\\s*=(?!=)"
    , -- delete process.env.NAME, del os.environ["NAME"]
      "\\bdel(?:ete)?\\s+" <> variable
    , -- a function whose name says so: setenv("NAME", url), putenv, stubEnv, with_env, env_remove, and not settingFromEnv
      "\\b(?:(?i:(?:un)?set(?!ting)|put|stub|del|with)\\w*(?i:env)\\w*|env_remove)" <> givenName
    , -- .env("NAME", url) of a command in Rust, while sys.env("NAME") in Scala reads
      "\\.env\\(\\s*" <> quotedName <> "\\s*,"
    ]
  where
    variable = "\\b(?:(?:process|Bun|import\\.meta)\\.env|os\\.environ)(?:\\.\\w+|\\[\\s*" <> quotedName <> "\\s*\\])"

-- | The name of a variable that a function is given: in brackets, or after a
-- blank as in Haskell.
givenName :: Text
givenName = "(?:\\(\\s*|[ \\t]+)" <> quotedName

-- | The name of a variable in quotes, with the name as a group of a pattern.
quotedName :: Text
quotedName = "[\"'`]" <> variableName <> "[\"'`]"

-- | Whether a text tells its reader to set a name that a code span holds
-- alone. The words that say so stand right before or after that span, or the
-- list of code spans that it is in: set, export or environment variable
-- before, environment variable, must be set or is set after.
toldToSet :: Text -> Text -> Bool
toldToSet text name = matches (regex (before <> "|" <> after)) text
  where
    before = "(?i:\\b(?:set|export)|\\benv(?:ironment)? var\\w*:?)\\s+" <> between <> alone
    between = "(?:(?:the|your|both|variables?)\\s+|" <> other <> parted <> ")*"
    after = alone <> "(?:" <> parted <> other <> ")*\\s+(?i:env(?:ironment)? var|" <> mustBeSet <> ")"
    -- a constant is set to its value too, so that is no such word
    mustBeSet = "(?:(?:must|should|(?:(?:needs?|has|have) )?to) be set\\b|(?:(?:is|are)(?: not)? )?set\\b(?!\\s+to\\b))"
    alone = spanOf (literal name)
    other = spanOf "[^`]*"
    -- a code span, in bold or not
    spanOf held = "\\**`" <> held <> "`\\**"
    parted = "[\\s,/]+(?:(?:and|or)\\s+)?"

-- | The name in the code span that opens each item of a list right under a
-- line that mentions variables or the environment. A line of another list is
-- such a line only when it ends in a colon.
listNames :: Page -> [Text]
listNames page = go [1 .. lineCount page]
  where
    go (n : rest)
      | headerWanted line
      , not (inList n) || ":" `T.isSuffixOf` T.stripEnd line =
          let (items, others) = span inList rest
           in [name | Bullet item <- map (classify page) items, Just name <- [capture itemName (itemContent item)]] <> go others
      | otherwise = go rest
      where
        line = lineAt page n
    go [] = []
    -- whether a line opens an item of a list, is set in or is empty
    inList n = case classify page n of
      Bullet _ -> True
      Blank -> True
      _ -> leadOf (lineAt page n) > 0

-- | The name in the code span that the text of a list's item opens with.
itemName :: Regex
itemName = regex "^\\**`([A-Z][A-Z0-9_]*)`"

-- | The environment variable names a text gives a value or exports, in
-- code blocks and spans, and the first column of a table about variables.
-- A delivery report is read for these alone, since its code spans also
-- name constants and error codes.
assignedNames :: Text -> [Text]
assignedNames text = nubOrd (filter accepted (assignments lines' <> tableNames lines'))
  where
    lines' = map T.unwords (joinedLines text)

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
    rowLines = concatMap tableRowLines (tables text)
    listed = concat (allCaptures listedWord text)

-- | A name shaped as a setting is, as a pattern.
settingPattern :: Text
settingPattern = "[A-Z][A-Z0-9]*(?:_[A-Z0-9]+)+"

settingShape :: Regex
settingShape = regex ("^" <> settingPattern <> "$")

-- | A single word in capitals in a code span, with a name shaped as a
-- setting in the code spans right before and after it, the three parted
-- by a slash or a comma.
listedWord :: Regex
listedWord = regex ("`" <> settingPattern <> "`\\s*[/,]\\s*`([A-Z][A-Z0-9]*)`(?=\\s*[/,]\\s*`" <> settingPattern <> "`)")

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

-- | Whether the header of a table, or the line over a list, mentions variables
-- or the environment.
headerWanted :: Text -> Bool
headerWanted = any (matches variableWord) . cells

-- | The start of a word for a variable or the environment.
variableWord :: Regex
variableWord = regexI "\\b(variable|env)"

-- | The names in the first cell of a row: one, or several parted by commas
-- or slashes or each in a code span of its own. A cell that holds other
-- words gives none.
firstCellNames :: Text -> [Text]
firstCellNames row =
  case cells row of
    (cell : _) ->
      let names = filter (not . T.null) (map (T.dropAround (\c -> c `elem` ("* \t" :: String))) (T.split (\c -> c `elem` (",/`" :: String)) cell))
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

-- | MS-NAMES of each delivered repository: the settings its root README
-- names, and the names its tests skip or stop early without that neither
-- the README nor the delivery report gives; unverified where the README
-- could not be read. Then the settings the report gives a value, against
-- the code of every delivered repository. A folder of examples counts only
-- for whether a setting is read, not for what its tests need or for the
-- longer names given in place of an unread setting. Each file is read once.
nameChecks :: CheckInput -> IO [Check]
nameChecks input = do
  (checks, hits) <- unzip <$> sequence [oneTarget target files | (target, Just files) <- trees]
  let placeOf name = listToMaybe [place | (held, Just place) <- concat hits, held == name]
  pure (concat checks <> reportVerdict rules trees (inputUnresolved input) (contextDelivery (inputContext input)) [(name, placeOf name) | name <- asked])
  where
    rules = inputRules input
    trees = deliveredTrees input
    report = reportText (inputContext input)
    asked = projectNames (assignedNames report)
    oneTarget target files = do
      let repo = targetRepo target
          -- a file with its text, or without where it could not be read
          withText path = (path,) <$> workspaceRead (inputWorkspace input) repo path
      readme <- mapM withText (find isReadme files)
      codeFiles <- mapM withText (filter isCodePath files)
      let code = [(path, text) | (path, Just text) <- codeFiles]
          -- the code outside the folders of examples
          ownCode = filter (not . matches examplePath . T.pack . fst) code
          envReads = concatMap (projectNames . envNames . snd) ownCode
          settings = firstReads code (maybe [] (settingNames (map snd code) envReads) (snd =<< readme))
          hits = firstReads code asked
          readmeChecks = case readme of
            Just (path, Nothing) ->
              [ (check rules "MS-NAMES" Unverified repo (T.pack path <> " could not be read, so its settings and those the tests need were not checked."))
                  { checkUrl = Just (fileUrl target path Nothing)
                  }
              ]
            Just (path, Just text)
              | not (null (unheld settings)) ->
                  unreadVerdict rules target (Readme path text) envReads settings
            _ ->
              [ c{checkUrl = Just (targetUrl target)}
              | c <- namesVerdict rules repo "README" [(name, T.pack <$> path) | (name, path) <- settings]
              ]
          needed = undocumented (Just report : map snd (maybeToList readme)) (unheld settings <> unheld hits) . skipName
          skips = concatMap (filter needed . uncurry skippingTests) ownCode
      pure (readmeChecks <> testsVerdict rules target skips, [(name, (\path -> T.pack path <> " of " <> repo) <$> found) | (name, found) <- hits])

-- | Each name with the first of the files that holds it as a whole word,
-- a file that is no test before a test, which may hold it only to check it,
-- and both before a program in a folder of examples. A compose file or a
-- Dockerfile comes after these and a file under @.github@ last of all: they
-- name a setting to set it, to pass it on or in a comment, not to read it,
-- and a workflow often names it only in a comment. A file that reads a
-- longer name ending in an underscore and the name, as
-- @CANTON_TEST_CLIENT_ID@ ends in @CLIENT_ID@, and not the name itself,
-- writes the name short, as a test's skip message does, and is passed over.
firstReads :: [(FilePath, Text)] -> [Text] -> [(Text, Maybe FilePath)]
firstReads files names = [(name, listToMaybe (holding name)) | name <- names]
  where
    ranked = [(path, text, envNames text) | (path, text) <- sortOn (rank . T.pack . fst) files]
    rank file = (".github/" `T.isPrefixOf` file, matches containerFile file, matches examplePath file, matches testPath file)
    holding name = [path | (path, text, fileReads) <- ranked, holds text, not (writesShort fileReads name)]
      where
        holds = holdsWord name

-- | Whether a file that reads these names from the environment writes a
-- name short: it reads a longer one that ends in an underscore and the
-- name, and not the name itself.
writesShort :: [Text] -> Text -> Bool
writesShort fileReads name = name `notElem` fileReads && any (`extends` name) fileReads

-- | Whether a name ends in an underscore and the other name.
extends :: Text -> Text -> Bool
extends name other = ("_" <> other) `T.isSuffixOf` name

-- | Whether a text holds a name as a whole word, case and all: @BSC_RPC@
-- is not in @SOON_BSC_RPC@.
holdsWord :: Text -> Text -> Bool
holdsWord name = matches (regex ("\\b" <> literal name <> "\\b"))

-- | Whether a text that holds a name uses it as a setting, and not as a
-- constant or an error code: in quotes after a word with @env@ in it, as a
-- field of the environment or of settings read from it, or after a dollar
-- with no backquote before it on the line, since a JavaScript string between
-- backquotes gives the value of a constant so.
usesAsSetting :: Text -> Text -> Bool
usesAsSetting name =
  matches . regex . T.intercalate "|" $
    [ -- env::var("NAME"), env = "NAME", process.env['NAME']
      "(?i:env)[\\w.:]*[^\\w,]*[\"']" <> whole
    , -- process.env.NAME, settings.NAME
      "(?i:env|config|settings|values)\\??\\." <> whole
    , -- const { NAME } = process.env, Bun.env or import.meta.env
      "\\{[^{}]*\\b" <> whole <> "[^{}]*\\}\\s*=\\s*(?:process|Bun|import\\.meta)\\.env\\b"
    , -- \$NAME, ${NAME:-5011}, ${?NAME}, $(NAME)
      "^[^`\\n]*\\$[{(?]*" <> whole
    ]
  where
    whole = literal name <> "\\b"

-- | Whether a name a delivered test needs is one the docs do not give:
-- each text of theirs could be read and does not hold it as a whole word,
-- and it does not end in a name they ask for and the code lacks, as
-- @CANTON_TEST_PARTY@ ends in @PARTY@, which the check of those covers.
undocumented :: [Maybe Text] -> [Text] -> Text -> Bool
undocumented texts asked name =
  accepted name
    && all (maybe False (not . holdsWord name)) texts
    && not (any (extends name) asked)

-- | The names of the settings that no file of the delivered code holds,
-- given each with the place that does.
unheld :: [(Text, Maybe place)] -> [Text]
unheld settings = [name | (name, Nothing) <- settings]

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
    notRead = unheld settings

-- | The check of the settings the delivery report gives a value, each with
-- the place in the delivered code that holds it. It is left out with no
-- delivered repository, and when the code of one was not read, as the
-- names may be there; it is marked when a commit it read is a guess. It
-- links the first of the report's comments that names a setting the code
-- does not, or that names any setting when the code names them all.
reportVerdict :: Rules -> [(Target, Maybe [FilePath])] -> [Text] -> [ReportComment] -> [(Text, Maybe Text)] -> [Check]
reportVerdict rules trees unresolved comments settings
  | not (allTreesRead trees unresolved) = []
  | otherwise =
      [ (markGuess trees c){checkUrl = address}
      | c <- namesVerdict rules "Delivery report" "delivery report" settings
      ]
  where
    address = listToMaybe [reportUrl comment | comment <- comments, any (`holdsWord` reportBody comment) looked]
    looked = case unheld settings of
      [] -> map fst settings
      missing -> missing

-- | The sentence that settings are read by the code, given whose they are
-- and each with the file that holds it, no longer than a fold shows of a
-- check's detail ('foldedDetail'): the names by the file that holds them;
-- where that is longer, the names of the files that hold fewest and the
-- count of the others in the file that holds most, so that a reader who
-- knows the names can tell where each one is; where that is longer too,
-- the counts in more of the files that hold most; and where even the
-- counts in all the files are, the count of files.
readByCode :: Text -> [(Text, Text)] -> Text
readByCode whose found = firstWithin foldedDetail (map counting (inits most)) inFiles
  where
    files = nubOrd (map snd found)
    byFile = Map.fromListWith (flip (<>)) [(file, [name]) | (name, file) <- found]
    namesIn file = Map.findWithDefault [] file byFile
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
-- delivered code does not name some of them, given the README, the names
-- the code reads from the environment, and each setting with the first
-- file of the code that holds it. The finding names the README's first
-- line that holds each unread one. Where the code reads each of them with
-- one prefix, as @CANTON_TEST_PARTY@ for @PARTY@, it names that prefix;
-- otherwise it names up to three names the code reads that end in an
-- underscore and one of them, and how many more there are. The other
-- settings pass beside it with the files that hold them ('readByCode'),
-- so that a reader can see a hit in a comment, and link the delivered code.
unreadVerdict :: Rules -> Target -> Readme -> [Text] -> [(Text, Maybe FilePath)] -> [Check]
unreadVerdict rules target (Readme path text) envReads settings =
  finding{checkUrl = Just (fileUrl target path line)}
    : [ (check rules "MS-NAMES" Pass (targetRepo target <> ": README settings the code reads") (readByCode "The README's other" found))
          { checkUrl = Just (targetUrl target)
          }
      | not (null found)
      ]
  where
    unread = unheld settings
    found = [(name, T.pack place) | (name, Just place) <- settings]
    numbered = zip [1 :: Int ..] (T.lines text)
    -- the first line that holds each unread name, and the first of these
    lineOf = [listToMaybe [n | (n, row) <- numbered, has row] | has <- map holdsWord unread]
    line = listToMaybe (sort (catMaybes lineOf))
    longer name = filter (`extends` name) envReads
    -- the names the code reads in their place: three to name, the others to count
    (instead, more) = splitAt 3 (nubOrd (concatMap longer unread))
    -- the prefix with which the code reads every unread name, from the
    -- names it reads in place of the first
    prefix = find readsEach [T.dropEnd (T.length name) long | name <- take 1 unread, long <- longer name]
    readsEach candidate = all ((`elem` envReads) . (candidate <>)) unread
    finding = check rules "MS-NAMES" Fail (targetRepo target) detail
    detail = T.pack path <> atLine <> " tells users to set " <> sentenceList named <> readInstead
    -- the one line that holds every unread name, or the line beside each
    (atLine, named) = case nubOrd lineOf of
      [one] -> (maybe "" ((" line " <>) . T.pack . show) one, unread)
      _ -> ("", [name <> maybe "" (\n -> " (line " <> T.pack (show n) <> ")") at | (name, at) <- zip unread lineOf])
    readInstead = case prefix of
      Just shared -> ", which the delivered code reads with the prefix " <> shared <> " that the README leaves out."
      Nothing
        | null instead -> ", which the delivered code does not name."
        | otherwise -> ", which the delivered code does not name; it reads " <> sentenceList (instead <> andMore) <> "."
    andMore = [T.pack (show (length more)) <> " more" | not (null more)]
