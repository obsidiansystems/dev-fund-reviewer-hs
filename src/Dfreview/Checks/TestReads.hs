-- | MS-NAMES of the delivered tests: the names a test reads from the
-- environment and skips or stops early without; a test that needs a name
-- the docs leave out is a finding. Tests are found by their shape in
-- Rust, Go, Python and JavaScript or TypeScript, the lines of each by
-- indentation, and its statements by the lines at its body's first
-- indentation. Nothing is parsed.
module Dfreview.Checks.TestReads (envNames, skippingTests, testSkips, testsVerdict, toolchain) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (find, isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Paths (isCodePath)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Regex (Regex, allCaptures, captures, matches, regex, regexI)
import Dfreview.Text (cut, plural, sentenceList)
import Dfreview.Types.Check (Check (..), Status (..), findingDetail, foldedDetail)
import Dfreview.Types.Milestone (Target (..))
import Dfreview.Workspace (Workspace, workspaceFiles, workspaceRead)
import System.FilePath (splitDirectories, takeFileName)

-- | The languages whose tests are read.
data Language = Rust | Go | Python | Script
  deriving stock (Eq, Show)

-- | A function of a file: its name, whether it is a test, and its lines,
-- counted from 0: where its marks start, its head, and the line after its
-- last.
data Unit = Unit
  { unitName :: Text
  , unitTest :: Bool
  , unitFrom :: Int
  , unitHead :: Int
  , unitEnd :: Int
  }

-- | Each name a test of a delivered repository skips or stops early
-- without, with the file and the test.
testSkips :: Workspace -> Text -> IO [(Text, FilePath, Text)]
testSkips workspace repo = concat <$> mapM inFile (filter (\path -> isCodePath path && isJust (languageOf path)) (fromMaybe [] (workspaceFiles workspace repo)))
  where
    inFile path = maybe [] (\text -> [(name, path, test) | (name, test) <- skippingTests path text]) <$> workspaceRead workspace repo path

-- | The check of the names a delivered repository's tests skip or stop
-- early without, given those the docs do not give, each with its tests by
-- file, and the first of those files as its address. The detail names the
-- tests where it fits in what the comment shows of it (a fold, for a check
-- at a guessed commit); otherwise it counts them by file, and where that
-- does not fit either, in all.
testsVerdict :: Rules -> Target -> [(Text, FilePath, Text)] -> [Check]
testsVerdict _ _ [] = []
testsVerdict rules target skips@((_, first, _) : _) =
  [(check rules "MS-NAMES" Fail (repo <> ": environment its tests read") detail){checkUrl = Just ("https://github.com/" <> repo <> "/blob/" <> targetSha target <> "/" <> T.pack first)}]
  where
    repo = targetRepo target
    names = nubOrd [name | (name, _, _) <- skips]
    tests = nubOrd [(path, test) | (_, path, test) <- skips]
    them = if length names > 1 then "them" else "it"
    shown = if targetGuessed target then foldedDetail else findingDetail
    detail = fromMaybe inAll (find ((<= shown) . T.length) [byFile True, byFile False])
    byFile named = T.intercalate "; " (map (testsOf named) names) <> notGiven
    inAll = sentenceList names <> (if length names > 1 then " are" else " is") <> " needed by " <> plural (length tests) "test" <> " in " <> plural (length (nubOrd (map fst tests))) "file" <> notGiven
    notGiven = ", and neither the README nor the delivery report names " <> them <> ". Without " <> them <> (if length tests == 1 then " the test skips or stops early, so a reader who follows those docs does not run it." else " they skip or stop early, so a reader who follows those docs does not run them.")
    testsOf named name = name <> " is needed by " <> T.intercalate " and " [plural (length found) "test" <> " of " <> T.pack path <> (if named then " (" <> T.intercalate ", " found <> ")" else "") | path <- nubOrd [path | (other, path, _) <- skips, other == name], let found = [test | (other, path', test) <- skips, other == name, path' == path]]

-- | The language of a file whose tests are read: Rust, JavaScript or
-- TypeScript, a Go test file, or a Python file of tests.
languageOf :: FilePath -> Maybe Language
languageOf path
  | ".rs" `isSuffixOf` path = Just Rust
  | "_test.go" `isSuffixOf` path = Just Go
  | ".py" `isSuffixOf` path && pythonTests = Just Python
  | any (`isSuffixOf` path) [".ts", ".tsx", ".mts", ".cts", ".js", ".jsx", ".mjs", ".cjs"] = Just Script
  | otherwise = Nothing
  where
    name = takeFileName path
    pythonTests = "test_" `isPrefixOf` name || "_test.py" `isSuffixOf` name || any (`elem` ["test", "tests"]) (splitDirectories path)

-- | Each name a test of a file skips or stops early without, with the
-- test's name: the test reads the name, and a line of the read's
-- statement or the next returns with nothing or skips. Names a toolchain
-- or a CI service sets or reads by itself are left out.
skippingTests :: FilePath -> Text -> [(Text, Text)]
skippingTests path text = case languageOf path of
  Just language
    | matches envRead text -> skippingIn language (zip [0 ..] (rowsOf text))
  _ -> []

-- | 'skippingTests' for the lines of a file of a language, each with its
-- number, counted from 0.
skippingIn :: Language -> [(Int, (Int, Text))] -> [(Text, Text)]
skippingIn language indexed = nubOrd [(name, unitName test) | (k, name) <- envReads, Just test <- [within k], stops test k]
  where
    found = units language (map snd indexed)
    within k = listToMaybe (reverse [unit | unit <- found, unitTest unit, unitFrom unit <= k, k < unitEnd unit])
    stops test = holds (statements language indexed test) stopping
    stopping body = matches bareReturn body || matches skipCall body
    envReads = [(k, name) | (k, (_, body)) <- indexed, not (comment language body), name <- envNames body, not (matches toolchain name)]

-- | Each line's indentation, and its text without the blanks around it.
rowsOf :: Text -> [(Int, Text)]
rowsOf text = [(T.length (T.takeWhile (`elem` (" \t" :: String)) line), T.strip line) | line <- T.splitOn "\n" text]

-- | The functions of a file, top to bottom. Marks wait for the function
-- below them and go on over deeper lines; a function goes on to the first
-- line as shallow as its head that does not go on with the line above.
units :: Language -> [(Int, Text)] -> [Unit]
units language rows = go Nothing (zip [0 ..] rows)
  where
    go _ [] = []
    go marks ((k, (indent, body)) : rest)
      | goesOn language body = go marks rest
      | isMark language body = go (Just (from, col, marked || testMark body)) rest
      | Just (name, isTest) <- headOf language marked body = Unit{unitName = name, unitTest = isTest, unitFrom = from, unitHead = k, unitEnd = k + 1 + length (takeWhile (inside indent) rest)} : go Nothing rest
      | indent > col = go marks rest
      | otherwise = go Nothing rest
      where
        (from, col, marked) = fromMaybe (k, indent, False) marks
    inside indent (_, (depth, body)) = goesOn language body || depth > indent
    testMark body = language == Rust && matches testAttribute body

-- | The function a line starts, given whether the marks above it hold a
-- Rust test attribute: its name, and whether it is a test.
headOf :: Language -> Bool -> Text -> Maybe (Text, Bool)
headOf language marked body = case language of
  Rust -> named rustFn (const marked)
  Go -> named goFunc (\name -> "Test" `T.isPrefixOf` name && name /= "TestMain")
  Python -> named pythonDef ("test" `T.isPrefixOf`)
  Script -> case captures scriptTest body of
    Just (title : _) -> Just (cut 80 title, True)
    _ -> named scriptFunction (const False)
  where
    named pattern isTest = case maybe [] (filter (not . T.null)) (captures pattern body) of
      (name : _) -> Just (name, isTest name)
      [] -> Nothing

-- | The code lines of a function, its head and marks first, then each
-- statement of its body: a statement starts at a line no deeper than the
-- body's first, and goes on over deeper lines and those that close a
-- bracket.
statements :: Language -> [(Int, (Int, Text))] -> Unit -> [[(Int, Text)]]
statements language indexed unit = parted (drop 1 bounds) [(k, body) | (k, (_, body)) <- inUnit, not (comment language body)]
  where
    inUnit = take (unitEnd unit - unitFrom unit) (drop (unitFrom unit) indexed)
    bodyRows = [(k, indent) | (k, (indent, body)) <- inUnit, k > unitHead unit, not (goesOn language body)]
    starts = case bodyRows of
      ((_, col) : _) -> [k | (k, indent) <- bodyRows, indent <= col]
      [] -> []
    bounds = unitFrom unit : starts <> [unitEnd unit]
    parted (next : more) rows = now : parted more later
      where
        (now, later) = span ((< next) . fst) rows
    parted [] _ = []

-- | Whether the statement of line k, or the next, holds a line that stops
-- the function, given its statements.
holds :: [[(Int, Text)]] -> (Text -> Bool) -> Int -> Bool
holds parts stopping k = any (any (stopping . snd)) (take 2 (drop (length (takeWhile (notElem k . map fst) parts)) parts))

-- | A comment line.
comment :: Language -> Text -> Bool
comment language body
  | language == Python = "#" `T.isPrefixOf` body
  | otherwise = "//" `T.isPrefixOf` body || "/*" `T.isPrefixOf` body

-- | A line that goes on with the line above it: a blank line, a comment,
-- or one that closes a bracket or opens a body.
goesOn :: Language -> Text -> Bool
goesOn language body = T.null body || comment language body || T.any (`elem` (")]}{" :: String)) (T.take 1 body)

-- | A line that marks the function below it: an attribute in Rust, a
-- decorator in Python.
isMark :: Language -> Text -> Bool
isMark language body = (language == Rust && "#" `T.isPrefixOf` body) || (language == Python && "@" `T.isPrefixOf` body)

rustFn :: Regex
rustFn = regex "^(?:pub(?:\\([^)]*\\))?\\s+)?(?:(?:const|async|unsafe|extern(?:\\s+\"[^\"]*\")?)\\s+)*fn\\s+([A-Za-z_]\\w*)"

-- | A Rust attribute whose last word is test, or starts with test and an
-- underscore, as tokio's test attribute is.
testAttribute :: Regex
testAttribute = regex "^#\\[\\s*(?:\\w+\\s*::\\s*)*test(?:_\\w*)?\\s*[\\](]"

goFunc :: Regex
goFunc = regex "^func\\s+(?:\\([^)]*\\)\\s*)?([A-Za-z_]\\w*)\\s*[\\[(]"

pythonDef :: Regex
pythonDef = regex "^(?:async\\s+)?def\\s+([A-Za-z_]\\w*)\\s*\\("

-- | A JavaScript test, with its title: it or test, the forms of one test
-- a runner takes (only, each and the like), then the call with the title.
scriptTest :: Regex
scriptTest = regex "^(?:it|test)(?:\\s*\\.\\s*(?:only|skip|todo|each|concurrent|sequential|skipIf|runIf|fails|failing|fixme|serial|retry)\\b(?:\\s*\\([^()]*\\))?)*\\s*\\(\\s*[\"'`]([^\"'`]*)"

-- | A JavaScript function with a name: a function declaration, or a
-- constant that holds a function.
scriptFunction :: Regex
scriptFunction = regex "^(?:export\\s+)?(?:default\\s+)?(?:async\\s+)?function\\b\\s*\\*?\\s*([A-Za-z_$][\\w$]*)|^(?:export\\s+)?(?:const|let|var)\\s+([A-Za-z_$][\\w$]*)\\s*(?::[^=]*)?=\\s*(?:async\\b\\s*)?(?:function\\b|\\([^()]*\\)\\s*(?::[^=]*)?=>|[A-Za-z_$][\\w$]*\\s*=>)"

-- | The names a text reads from the environment, as 'envRead' finds them.
envNames :: Text -> [Text]
envNames text = [name | groups <- allCaptures envRead text, name <- take 1 (filter (not . T.null) groups)]

-- | A read of the environment that names the variable, as Rust, Node,
-- Python and Go read one.
envRead :: Regex
envRead = regex "\\benv::var(?:_os)?\\(\\s*\"([A-Z][A-Z0-9_]*)\"|\\b(?:process|Bun)\\.env\\??\\.([A-Z][A-Z0-9_]*)|\\bprocess\\.env\\[\\s*['\"`]([A-Z][A-Z0-9_]*)['\"`]\\s*\\]|\\bimport\\.meta\\.env\\.([A-Z][A-Z0-9_]*)|\\bos\\.(?:environ(?:\\.get)?|getenv)\\s*[\\[(]\\s*['\"]([A-Z][A-Z0-9_]*)['\"]|\\bos\\.(?:Getenv|LookupEnv)\\(\\s*\"([A-Z][A-Z0-9_]*)\""

-- | A return with no value, or with one that says there is none.
bareReturn :: Regex
bareReturn = regex "\\breturn(?:\\s*(?:[;,})\\]]|$)|\\s+(?:None|null|undefined|nil|Ok\\(\\(\\)\\))(?![\\w$]))"

-- | A call that skips a test, and a mark or a form of a test that skips it
-- on a condition.
skipCall :: Regex
skipCall = regexI "\\bskip\\w*\\s*\\(\\s*(?:\\)|[rbfu]?[\"'`]|\\w+\\s*=)|\\bskip(?:if|unless)\\b|\\brunif\\b"

-- | Names a toolchain or a CI service sets or reads by itself: a test
-- reads one to learn where it runs, and a command gives one to a tool
-- rather than to the delivered code. Node's own names are listed, and Go's
-- are GO and one word, as @GOPATH@, so that a project's own @NODE_URL@ or
-- @GOVERNANCE_PARTY@ is checked.
toolchain :: Regex
toolchain = regex "^(?:CARGO_|RUSTC|RUSTUP_|RUSTFLAGS|GITHUB_|RUNNER_|ACTIONS_|NPM_|PNPM_|YARN_|NODE_(?:ENV|OPTIONS|PATH|DEBUG|NO_WARNINGS|EXTRA_CA_CERTS|TLS_REJECT_UNAUTHORIZED)$|PYTHON|PIP_|GO[A-Z0-9]+$|DOCKER_|COMPOSE_|KUBE|DPM_|DAML_|JAVA_|JDK_|SBT_|AWS_|GOOGLE_|AZURE_)"
