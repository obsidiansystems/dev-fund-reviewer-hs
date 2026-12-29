-- | MS-NAMES of the delivered tests: the names a test reads from the
-- environment and skips or stops early without; a test that needs a name
-- the docs leave out is a finding. Tests are found by their shape in
-- Rust, Go, Python and JavaScript or TypeScript, the lines of each by
-- indentation, and its statements by the lines at its body's first
-- indentation. Nothing is parsed. A name that a test hands to a function
-- of its file which reads it counts as read by the test.
module Dfreview.Checks.TestReads (Skip (..), envNames, projectNames, skippingTests, testsVerdict, variableName) where

import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.List (find, isSuffixOf, partition)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (failedDetail, fileUrl)
import Dfreview.Checks.Paths (testPath)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Regex (Regex, capture, filledGroups, matches, regex, regexI)
import Dfreview.Spec.Page (leadOf)
import Dfreview.Text (cut, firstWithin, isAre, linesOf, plural, sentenceList)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Milestone (Target (..))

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

-- | A line of a file.
data Line = Line
  { lineAt :: Int
  -- ^ Its number, counted from 0.
  , lineIndent :: Int
  , lineText :: Text
  -- ^ Its text without the blanks around it.
  }

-- | A name that a test skips or stops early without.
data Skip = Skip
  { skipName :: Text
  -- ^ The environment variable.
  , skipPath :: FilePath
  -- ^ The file of the test.
  , skipLine :: Int
  -- ^ The line that reads the name or hands it on, counted from 1.
  , skipTest :: Text
  -- ^ The test's name.
  }
  deriving stock (Eq, Show)

-- | The check of the names a delivered repository's tests skip or stop
-- early without, given those the docs do not give, with the line of the
-- first read as its address. Names that the same tests need stand together.
-- The detail names the tests where it fits in what the comment shows of it (a
-- fold, for a check at a guessed commit); otherwise it counts them by file,
-- and where that does not fit either, in all.
testsVerdict :: Rules -> Target -> [Skip] -> [Check]
testsVerdict rules target skips =
  [ (check rules "MS-NAMES" Fail (targetRepo target <> ": environment its tests read") detail)
      { checkUrl = Just (fileUrl target (skipPath skip) (Just (skipLine skip)))
      , checkCode = Just Undocumented
      }
  | skip <- take 1 skips
  ]
  where
    names = nubOrd (map skipName skips)
    tests = testsAmong skips
    testsAmong some = nubOrd [(skipPath skip, skipTest skip) | skip <- some]
    testsNeeding name = testsAmong (filter ((== name) . skipName) skips)
    several = length names > 1
    them = if several then "them" else "it"
    detail = firstWithin (failedDetail target) [byFile True, byFile False] inAll
    byFile named = T.intercalate "; " (map (testsOf named) (nubOrd (map testsNeeding names))) <> notGiven
    inAll =
      needed names
        <> plural (length tests) "test"
        <> " in "
        <> plural (length (nubOrd (map fst tests))) "file"
        <> notGiven
    notGiven = ", and neither the README nor the delivery report names " <> them <> ". Without " <> them <> notRun
    notRun
      | length tests == 1 = " the test skips or stops early, so a reader who follows those docs does not run it."
      | otherwise = " they skip or stop early, so a reader who follows those docs does not run them."
    needed some = sentenceList some <> " " <> isAre (length some) <> " needed by "
    testsOf named needing =
      needed [name | name <- names, testsNeeding name == needing]
        <> T.intercalate " and " (map ofFile (nubOrd (map fst needing)))
      where
        ofFile path = plural (length found) "test" <> " of " <> T.pack path <> (if named then " (" <> T.intercalate ", " found <> ")" else "")
          where
            found = [test | (file, test) <- needing, file == path]

-- | The language of a file whose tests are read: Rust, JavaScript or
-- TypeScript, a Go test file, or a Python file of tests.
languageOf :: FilePath -> Maybe Language
languageOf path
  | ".rs" `isSuffixOf` path = Just Rust
  | "_test.go" `isSuffixOf` path = Just Go
  | ".py" `isSuffixOf` path && matches testPath (T.pack path) = Just Python
  | any (`isSuffixOf` path) scriptEndings = Just Script
  | otherwise = Nothing

-- | How the name of a JavaScript or TypeScript file ends.
scriptEndings :: [FilePath]
scriptEndings = [".ts", ".tsx", ".mts", ".cts", ".js", ".jsx", ".mjs", ".cjs"]

-- | Each name a test of a file skips or stops early without, at the first
-- such read in the test: the test reads the name, and a line of the read's
-- statement or the next returns with nothing or skips. Names a toolchain
-- or a CI service sets or reads by itself are left out, and a file of
-- another language gives none. The names it hands to a function that does
-- so come last ('handedNames').
skippingTests :: FilePath -> Text -> [Skip]
skippingTests path text = case languageOf path of
  Just language
    | any (`matches` text) [envRead, parameterRead] -> skippingIn language path (linesIn text)
  _ -> []

-- | 'skippingTests' for the lines of a file of a language.
skippingIn :: Language -> FilePath -> [Line] -> [Skip]
skippingIn language path rows =
  nubOrdOn (\skip -> (skipName skip, skipTest skip)) (ownNames <> handedNames path functions tests)
  where
    (tests, functions) = partition (unitTest . fst) [(unit, statements language rows unit) | unit <- units language rows]
    -- the names that tests read themselves
    ownNames =
      [ skipAt path test name k
      | Line{lineAt = k, lineText = body} <- codeLines language rows
      , name <- projectNames (envNames body)
      , Just (test, parts) <- [within k]
      , holds parts stopping k
      ]
    -- the inner of two nested tests comes first
    innerFirst = reverse tests
    within k = find (\(test, _) -> unitFrom test <= k && k < unitEnd test) innerFirst
    stopping body = matches bareReturn body || matches skipCall body

-- | The name that a test of the file goes without, at a line counted from 0.
skipAt :: FilePath -> Unit -> Text -> Int -> Skip
skipAt path test name k = Skip{skipName = name, skipPath = path, skipLine = k + 1, skipTest = unitName test}

-- | The names that tests hand as text to a function of the file which reads
-- the environment by that parameter and, where it finds nothing, skips or
-- returns with nothing, given the functions and the tests with their
-- statements. A skip ends the test that made the call, also through one
-- function more. A return ends the function alone, so it counts for a test
-- that does nothing but call it.
handedNames :: FilePath -> [(Unit, [[Line]])] -> [(Unit, [[Line]])] -> [Skip]
handedNames path functions tests =
  [ skipAt path test name k
  | (test, parts) <- tests
  , (name, k) <-
      concat
        [ handedTo skipping parts
        , -- two parts are the test's head and its one statement
          [hit | length parts == 2, hit <- handedTo returning parts]
        , [hit | (call, hits) <- further, any (matches call . joined) parts, hit <- hits]
        ]
  ]
  where
    skipping = readers skipCall
    returning = readers bareReturn
    -- a call of each function, with the names it hands to one that skips
    further = [(callOf unit "", handedTo skipping parts) | (unit, parts) <- functions]
    handedTo calls parts =
      [ (name, k)
      | part@(Line{lineAt = k} : _) <- parts
      , call <- calls
      , name <- projectNames (filledGroups call (joined part))
      ]
    -- a call of each function that reads a parameter and stops so, with the
    -- text it gets for that parameter
    readers stop =
      [ callOf unit ("(?:[^,()\"']*,){" <> T.pack (show (T.count "," before)) <> "}\\s*[\"']" <> variableName <> "[\"']")
      | (unit, parts@(top : _)) <- functions
      , Line{lineAt = k, lineText = body} <- concat parts
      , parameter <- filledGroups parameterRead body
      , Just before <- [capture (regex ("\\(((?:[^,()]*,)*)\\s*" <> parameter <> "\\b")) (joined top)]
      , all (\pattern -> holds parts (matches pattern) k) [absent, stop]
      ]
    joined = T.unwords . map lineText

-- | A statement that calls the function, and may give a name to what it
-- returns or return it, and what comes next in the call. A call under a
-- condition or within an expression is no such statement.
callOf :: Unit -> Text -> Regex
callOf unit next = regex ("^(?:[\\w ,]+:?=\\s*|return\\s+)?" <> unitName unit <> "\\s*\\(\\s*" <> next)

-- | The lines of a text.
linesIn :: Text -> [Line]
linesIn text =
  [ Line{lineAt = k, lineIndent = leadOf line, lineText = T.strip line}
  | (k, line) <- zip [0 ..] (linesOf text)
  ]

-- | The functions of a file, top to bottom. Marks wait for the function
-- below them and go on over deeper lines; a function goes on to the first
-- line as shallow as its head that does not go on with the line above.
units :: Language -> [Line] -> [Unit]
units language = go Nothing
  where
    go _ [] = []
    go marks (Line{lineAt = k, lineIndent = indent, lineText = body} : rest)
      | goesOn language body = go marks rest
      | isMark language body = go (Just (from, col, marked || testMark body)) rest
      | Just (name, isTest) <- headOf language marked body =
          Unit{unitName = name, unitTest = isTest, unitFrom = from, unitHead = k, unitEnd = end} : go Nothing rest
      | indent > col = go marks rest
      | otherwise = go Nothing rest
      where
        (from, col, marked) = fromMaybe (k, indent, False) marks
        end = k + 1 + length (takeWhile (inside indent) rest)
    inside indent line = goesOn language (lineText line) || lineIndent line > indent
    testMark body = language == Rust && matches testAttribute body

-- | The function a line starts, given whether the marks above it hold a
-- Rust test attribute: its name, and whether it is a test. Of a script
-- only the tests are read, each by its title.
headOf :: Language -> Bool -> Text -> Maybe (Text, Bool)
headOf language marked body = case language of
  Rust -> (,marked) <$> capture rustFn body
  Go -> (\name -> (name, "Test" `T.isPrefixOf` name && name /= "TestMain")) <$> capture goFunc body
  Python -> (\name -> (name, "test" `T.isPrefixOf` name)) <$> capture pythonDef body
  Script -> (\title -> (cut 80 title, True)) <$> capture scriptTest body

-- | The code lines of a function, its head and marks first, then each
-- statement of its body: a statement starts at a line no deeper than the
-- body's first, and goes on over deeper lines and those that close a
-- bracket.
statements :: Language -> [Line] -> Unit -> [[Line]]
statements language rows unit = parted (starts <> [unitEnd unit]) (codeLines language inUnit)
  where
    from = unitFrom unit
    inUnit = take (unitEnd unit - from) (drop from rows)
    bodyRows = [line | line <- inUnit, lineAt line > unitHead unit, not (goesOn language (lineText line))]
    starts = case bodyRows of
      first : _ -> [lineAt line | line <- bodyRows, lineIndent line <= lineIndent first]
      [] -> []
    parted (next : more) left = now : parted more later
      where
        (now, later) = span ((< next) . lineAt) left
    parted [] _ = []

-- | Whether the statement of line k, or the next, holds a line that stops
-- the function, given its statements.
holds :: [[Line]] -> (Text -> Bool) -> Int -> Bool
holds parts stopping k = any (any (stopping . lineText)) (take 2 (dropWhile (notElem k . map lineAt) parts))

-- | The lines but for the comments.
codeLines :: Language -> [Line] -> [Line]
codeLines language = filter (not . comment language . lineText)

-- | A comment line.
comment :: Language -> Text -> Bool
comment language body = case language of
  Python -> "#" `T.isPrefixOf` body
  Rust -> slashes
  Go -> slashes
  Script -> slashes
  where
    slashes = "//" `T.isPrefixOf` body || "/*" `T.isPrefixOf` body

-- | A line that goes on with the line above it: a blank line, a comment,
-- or one that closes a bracket or opens a body.
goesOn :: Language -> Text -> Bool
goesOn language body = T.null body || comment language body || T.any (`elem` (")]}{" :: String)) (T.take 1 body)

-- | A line that marks the function below it: an attribute in Rust, a
-- decorator in Python.
isMark :: Language -> Text -> Bool
isMark language body = case language of
  Rust -> "#" `T.isPrefixOf` body
  Python -> "@" `T.isPrefixOf` body
  Go -> False
  Script -> False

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

-- | The names a text reads from the environment, as 'envRead' finds them.
envNames :: Text -> [Text]
envNames = filledGroups envRead

-- | A read of the environment that names the variable, as Rust, Node, Bun,
-- Vite, Python and Go read one.
envRead :: Regex
envRead =
  regex . T.intercalate "|" $
    [ -- Rust
      "\\benv::var(?:_os)?\\(\\s*\"" <> name <> "\""
    , -- Node and Bun, by field and by index
      "\\b(?:process|Bun)\\.env\\??\\." <> name
    , "\\b(?:process|Bun)\\.env(?:\\?\\.)?\\[\\s*['\"`]" <> name <> "['\"`]\\s*\\]"
    , -- Vite, but for its own names
      "\\bimport\\.meta\\.env\\.(?!(?:" <> viteNames <> ")\\b)" <> name
    , -- Python, by index or by a call
      "\\bos\\.(?:environ(?:\\.get)?|getenv)\\s*[\\[(]\\s*['\"]" <> name <> "['\"]"
    , -- Go
      "\\bos\\.(?:Getenv|LookupEnv)\\(\\s*\"" <> name <> "\""
    , -- Python, a name looked for in the whole environment
      "['\"]" <> name <> "['\"]\\s+(?:not\\s+)?in\\s+os\\.environ(?!\\w|\\.get|\\s*\\[)"
    ]
  where
    name = variableName

-- | The names that Vite itself sets in @import.meta.env@, as a pattern.
viteNames :: Text
viteNames = "BASE_URL|MODE|DEV|PROD|SSR"

-- | The name of an environment variable, as a group of a pattern.
variableName :: Text
variableName = "([A-Z][A-Z0-9_]*)"

-- | A read of the environment by a variable of the code, as Rust, Go and
-- Python write one.
parameterRead :: Regex
parameterRead = regex "(?:\\benv::var(?:_os)?|\\bos\\.(?:Getenv|LookupEnv|getenv|environ\\.get))\\(\\s*&?([a-z_]\\w*)\\s*[),]"

-- | A test that a value is not there, as Rust, Go and Python write one.
absent :: Regex
absent = regex "(?:^|\\))\\s*else\\s*\\{|\\bis_(?:err|none)\\(|==\\s*\"\"|!\\w+\\s*\\{|\\bif\\s+not\\b|\\bis\\s+None\\b"

-- | A return with no value, or with one that says there is none.
bareReturn :: Regex
bareReturn = regex "\\breturn(?:\\s*(?:[;,})\\]]|$)|\\s+(?:None|null|undefined|nil|Ok\\(\\(\\)\\))(?![\\w$]))"

-- | A call that skips a test, and a mark or a form of a test that skips it
-- on a condition.
skipCall :: Regex
skipCall = regexI "\\bskip\\w*\\s*\\(\\s*(?:\\)|[rbfu]?[\"'`]|\\w+\\s*=)|\\bskip(?:if|unless)\\b|\\brunif\\b"

-- | The names but for those a toolchain or a CI service sets or reads by
-- itself.
projectNames :: [Text] -> [Text]
projectNames = filter (not . matches toolchain)

-- | Names a toolchain or a CI service sets or reads by itself: a test
-- reads one to learn where it runs, and a command gives one to a tool
-- rather than to the delivered code. Node's own names are listed, and Go's
-- are GO and one word, as @GOPATH@, so that a project's own @NODE_URL@ or
-- @GOVERNANCE_PARTY@ is checked.
toolchain :: Regex
toolchain = regex "^(?:CARGO_|RUSTC|RUSTUP_|RUSTFLAGS|GITHUB_|RUNNER_|ACTIONS_|NPM_|PNPM_|YARN_|NODE_(?:ENV|OPTIONS|PATH|DEBUG|NO_WARNINGS|EXTRA_CA_CERTS|TLS_REJECT_UNAUTHORIZED)$|PYTHON|PIP_|GO[A-Z0-9]+$|DOCKER_|COMPOSE_|KUBE|DPM_|DAML_|JAVA_|JDK_|SBT_|AWS_|GOOGLE_|AZURE_)"
