-- | MS-NAMES: the environment variables a repository's README tells users to
-- set, against the code at the delivered commit. The extraction is pure; the
-- check reads the README and searches the delivered files.
module Dfreview.Checks.Names (settingNames, nameChecks) where

import Data.List (find)
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.Paths (isCodePath, isReadme)
import Dfreview.Config (check)
import Dfreview.Regex (Regex, allCaptures, matches, regex, regexI)
import Dfreview.Text (sentenceList)
import Dfreview.Types.Check (Check (..), Status (..))
import Dfreview.Types.Milestone (Context (..), Target (..))
import Dfreview.Workspace (Hit (..), workspaceFiles, workspaceRead, workspaceSearch)

-- | The environment variable names a README tells users to set: assignments
-- in code blocks and spans, and the first column of a table about
-- variables. Names every program has, and words that only look like names,
-- are left out.
settingNames :: Text -> [Text]
settingNames text = orderedUnique (filter accepted (assignments lines' <> tableNames lines'))
  where
    lines' = T.splitOn "\n" text

-- | Names in @export NAME=@ and @NAME=value@ lines: everywhere in a code
-- block, and in code spans outside one.
assignments :: [Text] -> [Text]
assignments = snd . foldl' step (False, [])
  where
    step (inFence, names) line
      | isFence line = (not inFence, names)
      | inFence = (inFence, names <> namesIn line)
      | otherwise = (inFence, names <> concatMap namesIn (spans line))
    namesIn piece = [name | (name : _) <- allCaptures assignmentRe piece]
    spans line = concat (allCaptures spanRe line)

isFence :: Text -> Bool
isFence line =
  let trimmed = T.stripStart line
   in "```" `T.isPrefixOf` trimmed || "~~~" `T.isPrefixOf` trimmed

assignmentRe :: Regex
assignmentRe = regex "(?:^|[\\s;(])(?:export\\s+|set\\s+|\\$env:)?([A-Z][A-Z0-9_]*[A-Z0-9])="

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
              names = if headerWanted header then mapMaybe firstCellName rows else []
           in names <> go (dropWhile isRow rest)
    go (_ : rest) = go rest
    go [] = []

isRow :: Text -> Bool
isRow line = "|" `T.isPrefixOf` T.stripStart line

isSeparator :: Text -> Bool
isSeparator line = "-" `T.isInfixOf` line && T.all (`elem` ("-:| \t" :: String)) line

headerWanted :: Text -> Bool
headerWanted header = any (matches (regexI "\\b(variable|env)")) (cells header)

firstCellName :: Text -> Maybe Text
firstCellName row =
  case cells row of
    (cell : _) ->
      let name = T.dropAround (\c -> c `elem` ("`* \t" :: String)) cell
       in if validName name then Just name else Nothing
    [] -> Nothing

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
    [ "PATH", "HOME", "USER", "LOGNAME", "SHELL", "PWD", "OLDPWD", "TERM"
    , "LANG", "LANGUAGE", "LC_ALL", "TMPDIR", "TMP", "TEMP", "HOSTNAME"
    , "UID", "GID", "PAGER", "EDITOR", "NAME", "VERSION", "CI"
    , "GITHUB_TOKEN", "GH_TOKEN", "DOCKER_HOST"
    ]

-- | Words in capitals that are not environment variables.
docWords :: Set Text
docWords =
  Set.fromList
    [ "README", "API", "JSON", "HTTP", "HTTPS", "DAML", "URL", "URI", "SDK"
    , "CLI", "ID", "US", "CC", "CIP", "NFT", "TVL", "SQL", "HTML", "CSS"
    , "YAML", "TOML", "LICENSE", "OS", "CPU", "RAM", "SSH", "TLS", "SSL"
    , "GMT", "UTC", "AM", "PM"
    ]

orderedUnique :: [Text] -> [Text]
orderedUnique = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | MS-NAMES of each delivered repository that has a root README.
nameChecks :: CheckInput -> IO [Check]
nameChecks input = fmap concat (mapM (oneTarget input) (contextTargets (inputContext input)))

oneTarget :: CheckInput -> Target -> IO [Check]
oneTarget input target =
  case workspaceFiles workspace repo of
    Nothing -> pure []
    Just files -> case find isReadme files of
      Nothing -> pure []
      Just readme -> do
        text <- workspaceRead workspace repo readme
        case text of
          Nothing -> pure []
          Just readmeText -> do
            let names = settingNames readmeText
                rules = inputRules input
            if null names
              then pure []
              else do
                searched <-
                  mapM
                    ( \name -> do
                        hits <- workspaceSearch workspace repo name
                        pure (name, hits)
                    )
                    names
                let notRead = [name | (name, hits) <- searched, not (any (isCodePath . hitPath) hits)]
                    found = [name | name <- names, name `notElem` notRead]
                pure
                  [ if null notRead
                      then
                        check rules "MS-NAMES" Pass repo ("The README's settings are read by the code: " <> sentenceList found <> ".")
                      else
                        check
                          rules
                          "MS-NAMES"
                          Fail
                          repo
                          ( "The README tells users to set "
                              <> sentenceList notRead
                              <> ", which the delivered code does not read."
                          )
                  ]
  where
    repo = targetRepo target
    workspace = inputWorkspace input
