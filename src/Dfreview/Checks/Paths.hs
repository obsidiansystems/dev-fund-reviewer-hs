-- | Reading repository paths and the special root files out of the delivery
-- report and a delivered tree. Kept apart from the checks so that the
-- decisions can be read without the network.
module Dfreview.Checks.Paths
  ( candidatePaths
  , looseNames
  , pathNames
  , pathLabels
  , linkedPlace
  , knownExtensions
  , pathInFiles
  , exactPathInFiles
  , licenseFiles
  , isReadme
  , isCodePath
  , containerFile
  , testPath
  , libraryName
  , sharedEnding
  , examplePath
  , mayBeServed
  , mayBeBuilt
  ) where

import Data.Char (isUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Url (LinkKind (..), classifyLink)
import Dfreview.Markdown (Link (..), links)
import Dfreview.Regex (Regex, literal, matches, regex, regexI)
import Dfreview.Workspace (skipFolders)
import System.FilePath (splitDirectories, takeExtension)

-- | The repository paths a piece of report text names in code spans: the
-- files with a known ending, and the folders with a slash at the end. A span
-- that holds a command contributes the path-shaped words of that command.
-- A pattern with @*@ or @?@ and the ending of many files' names are no path.
candidatePaths :: [Text] -> [Text]
candidatePaths = nubOrd . map withoutEndSlash . concatMap (filter isPath . pathWords)
  where
    isPath word = not (T.any (`elem` ("*?" :: String)) word) && ("/" `T.isSuffixOf` word || isKnownFile word)

-- | The names in code spans that are no candidate path, but start at a
-- folder at the root of a tree with these files: a folder with no slash at
-- the end, as @pkg\/crypto@, or a pattern, as @src\/**\/*.rs@. Such a name may
-- still be a branch's or a package's. Another name with a slash, as
-- @acme\/sdk@, may be a repository's, and @pkg\/crypto.Sign@ names a function.
looseNames :: [FilePath] -> [Text] -> [Text]
looseNames files spans = [name | name <- nubOrd (concatMap pathNames spans), belowRoot name, name `notElem` sure]
  where
    sure = candidatePaths spans
    belowRoot name = T.takeWhile (/= '/') name `Set.member` folders && matches belowFolder name
    folders = Set.fromList [T.pack folder | (folder, '/' : _) <- map (break (== '/')) files]

-- | A folder's name and what follows it: plain names, or a pattern, which
-- may hold a dot. It has at most three wildcards, as PCRE gives up on a
-- match that has too many ways to try.
belowFolder :: Regex
belowFolder = regex "^[^/]+/(?:[\\w/-]+|(?:[\\w./-]*(?:\\*\\*/|[*?])){1,3}[\\w./-]*)$"

-- | The words of a code span that may be paths, with no slash at their end.
pathNames :: Text -> [Text]
pathNames = map withoutEndSlash . pathWords

-- | The labels of a text's links to a file or a folder that name only the
-- path there, the end of it, as @Order.daml@, or a folder that it lies in,
-- each with the line of its link. The path may have its repository in front,
-- as in @acme\/sdk\/Order.daml@. The check of the link looks that path up.
pathLabels :: Text -> [(Int, Text)]
pathLabels text =
  [ (line, label)
  | Link{linkUrl = url, linkLabel = label, linkLine = line} <- links text
  , Just place <- [linkedPlace url]
  , all (pathInFiles [T.unpack place]) (pathNames label)
  ]

-- | The file or the folder that an address on GitHub leads to, its
-- repository in front, as @acme\/sdk\/src\/Order.daml@.
linkedPlace :: Text -> Maybe Text
linkedPlace url = case classifyLink url of
  LinkBlob repo _ path -> Just (repo <> "/" <> path)
  LinkTree repo _ path -> Just (repo <> "/" <> path)
  _ -> Nothing

-- | The words of a code span that may be paths, without the punctuation
-- around them. Words that only look like paths (a domain, a package scope, a
-- line with @..@, a place on a server or a machine such as @\/api\/v1\/@) are
-- left out.
pathWords :: Text -> [Text]
pathWords = mapMaybe cleanWord . T.words

cleanWord :: Text -> Maybe Text
cleanWord token
  | T.null word = Nothing
  | "://" `T.isInfixOf` word = Nothing
  | "…" `T.isInfixOf` word = Nothing
  | "/" `T.isPrefixOf` word = Nothing
  | any dottedSegment (T.splitOn "/" withoutPrefix) = Nothing
  | isFundDocument word = Nothing
  | "@" `T.isPrefixOf` word = Nothing
  | looksLikeDomain word = Nothing
  | otherwise = Just withoutPrefix
  where
    word = trimPunctuation token
    withoutPrefix = dropDotSlash word

withoutEndSlash :: Text -> Text
withoutEndSlash = T.dropWhileEnd (== '/')

-- | The words around a path in prose: quotes, brackets and a full stop
-- after it. A dot in front is the name's own, as in @.github@.
trimPunctuation :: Text -> Text
trimPunctuation =
  T.dropWhileEnd (`elem` ('.' : around))
    . T.dropWhile (`elem` around)
    . T.strip
  where
    around = ",;:()[]{}<>\"'" :: String

-- | Whether a path is a document with no folder whose name does not start
-- with a capital, as @version.txt@ is. Such a file may be one that a
-- deployment serves or a build writes rather than one the repository holds,
-- so a tree without it leaves it unverified rather than missing; a tree
-- that holds it still counts it.
mayBeServed :: Text -> Bool
mayBeServed path =
  T.all (/= '/') path
    && not (T.any isUpper (T.take 1 path))
    && extensionOf path `elem` documentExtensions

-- | Whether a path is, or lies in, a folder that a build or an install
-- writes. A tree rarely holds such a file, so one without it leaves it
-- unverified.
mayBeBuilt :: Text -> Bool
mayBeBuilt = any (`elem` builtFolders) . splitDirectories . T.unpack . T.toLower

-- | The folders that a build or an install writes: @out@, and those that a
-- search of the delivered code skips.
builtFolders :: [FilePath]
builtFolders = "out" : skipFolders

-- | The endings of a document: a page of Markdown or plain text.
-- reStructuredText and AsciiDoc count as plain text.
documentExtensions :: [Text]
documentExtensions = ["md", "markdown", "txt", "rst", "adoc"]

-- | A path's ending in lower case, without the dot before it.
extensionOf :: Text -> Text
extensionOf = T.drop 1 . T.toLower . T.pack . takeExtension . T.unpack

dropDotSlash :: Text -> Text
dropDotSlash text =
  maybe text dropDotSlash (T.stripPrefix "./" text)

isKnownFile :: Text -> Bool
isKnownFile path =
  let ext = extensionOf path
      name = T.takeWhileEnd (/= '/') path
   in ext `elem` knownExtensions && T.length name > T.length ext + 1 && not (matches sharedEnding name)

-- | A name that is only the ending of many files' names, as @_test.go@,
-- @.spec.ts@ and @.d.ts@ are.
sharedEnding :: Regex
sharedEnding = regexI "^(?:_test|\\.(?:test|spec|d))\\.\\w+$"

-- | The endings of the files a report may name.
knownExtensions :: [Text]
knownExtensions = documentExtensions <> sourceExtensions

-- | The endings of the files that are no document: source, settings, data
-- and PDF.
sourceExtensions :: [Text]
sourceExtensions =
  [ "ts"
  , "tsx"
  , "js"
  , "mjs"
  , "rs"
  , "go"
  , "py"
  , "hs"
  , "lhs"
  , "daml"
  , "scala"
  , "java"
  , "kt"
  , "cs"
  , "sol"
  , "json"
  , "yaml"
  , "yml"
  , "toml"
  , "sh"
  , "nix"
  , "cabal"
  , "proto"
  , "pdf"
  ]

-- | A segment that only shortens a path with dots, like @...@ or @..@.
dottedSegment :: Text -> Bool
dottedSegment segment = segment == "." || (T.length segment >= 2 && T.all (== '.') segment)

isFundDocument :: Text -> Bool
isFundDocument path = any (`T.isPrefixOf` path) ["proposals/", "rfps/", ".well-known/"]

looksLikeDomain :: Text -> Bool
looksLikeDomain path =
  case T.splitOn "/" path of
    (head' : _) -> matches (regexI "^[A-Za-z0-9-]+\\.(com|io|org|net|dev|xyz|ai)$") head'
    [] -> False

-- | Whether a tree with these files holds the path, exactly, as the tail of
-- a longer path, or as a folder that some file lies in. A report may write
-- @src\/Foo.hs@ for @services\/a\/src\/Foo.hs@, and @docs\/@ for a folder. In
-- a pattern, @**@ with a slash stands for any number of folders, @*@ for any
-- part of one name, and @?@ for one character of it.
pathInFiles :: [FilePath] -> Text -> Bool
pathInFiles files path = any (matches held . T.pack) files
  where
    held = regex ("(?:^|/)" <> wildcards (literal path) <> "(?:/|$)")
    wildcards = T.replace "\\?" "[^/]" . T.replace "\\*" "[^/]*" . T.replace "\\*\\*\\/" "(?:[^/]+/)*"

-- | Whether a tree with these files holds the path itself, as a file or as
-- a folder that some file lies in. A link names the whole path.
exactPathInFiles :: [FilePath] -> Text -> Bool
exactPathInFiles files path = any holds files
  where
    holds file = T.pack file == path || (path <> "/") `T.isPrefixOf` T.pack file

-- | The license files at the root of a tree. Any extension counts:
-- @LICENSE@, @LICENCE.md@, @COPYING.LESSER@.
licenseFiles :: [FilePath] -> [FilePath]
licenseFiles files = [file | file <- files, notElem '/' file, isLicense (T.pack file)]

isLicense :: Text -> Bool
isLicense name = matches (regexI "^(licen[cs]e|copying)([.-][^/]*)?$") name

-- | A root README of a repository.
isReadme :: FilePath -> Bool
isReadme path = notElem '/' path && T.toLower (T.pack path) `elem` readmeNames

readmeNames :: [Text]
readmeNames = ["readme", "readme.md", "readme.markdown", "readme.txt", "readme.rst"]

-- | A file of a delivered repository that may read a setting. READMEs and
-- other documents, changelogs, @.env@ files, and samples and templates
-- such as @env.sample@ only tell a reader about the setting or give it a
-- value, and so does what a folder of examples holds beside its programs
-- ('programFile'), which a reader runs. The folders of dependencies and
-- build output hold no code of the delivery's own, so a name found there
-- alone is not read by the code.
isCodePath :: FilePath -> Bool
isCodePath path =
  let parts = map T.toLower (T.splitOn "/" (T.pack path))
      base = if null parts then "" else last parts
   in not (isReadme path)
        && base `notElem` readmeNames
        && not (any (`T.isSuffixOf` base) documentEndings)
        && not ("changelog" `T.isPrefixOf` base || ".env" `T.isPrefixOf` base || ".env" `T.isSuffixOf` base)
        && not (any (`elem` sampleWords) (drop 1 (T.splitOn "." base)))
        && all (`notElem` noCodeFolders) parts
        && (matches programFile base || not (matches examplePath (T.pack path)))

-- | How the name of a document ends.
documentEndings :: [Text]
documentEndings = [".md", ".markdown", ".mdx", ".rst", ".adoc"]

-- | The words that mark a file as a sample where one stands after a dot of
-- its name, as in @env.sample@ and @config.example.json@.
sampleWords :: [Text]
sampleWords = ["example", "sample", "template", "tmpl", "tpl", "dist"]

-- | The folders that hold no code of the delivery's own: documentation,
-- and those a search of the delivered code skips.
noCodeFolders :: [Text]
noCodeFolders = ["docs", "doc"] <> map T.pack skipFolders

-- | The name of a program's source file.
programFile :: Regex
programFile = regexI "\\.(rs|go|py|[cm]?[jt]sx?|java|kt|scala|cs|hs|sh)$"

-- | The path of a file in a folder of examples.
examplePath :: Regex
examplePath = regexI "(^|/)examples?/"

-- | The path of a compose file or a Dockerfile, which sets a setting or
-- passes it on rather than reads it.
containerFile :: Regex
containerFile = regexI "(^|/)((docker-)?compose([.-][^/]*)?\\.ya?ml|([^/]*\\.)?dockerfile(\\.[^/]*)?)$"

-- | The path of a test: a file in a tests folder, or one named as a test.
testPath :: Regex
testPath = regexI "(?:\\b|_)tests?/|__tests__/|\\.test\\.|_test\\.|\\.spec\\.|\\btest_[\\w.-]*\\.py"

-- | The name of a library that reads as a script's, such as @Node.js@. A
-- name in lower case is taken for a script's own.
libraryName :: Regex
libraryName = regex "^[A-Z][^/]*\\.(?i:js)$"
