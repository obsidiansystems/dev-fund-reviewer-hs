-- | Readers of the two files a Python plan reads, @pyproject.toml@ and
-- @requirements.txt@. They read the shapes pip and a build read: an array
-- of strings in a table, and plain requirement lines. Anything else is left
-- out, never guessed at.
module Dfreview.Sandbox.Plan.Python
  ( tomlArray
  , requirementLines
  , isRequirement
  , pytestWanted
  , pythonMinor
  ) where

import Data.Char (isSpace)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex

-- | A PEP 508 requirement without an address: a name, optional extras, a
-- version, and an environment marker. What @pip@ takes, and what the plan
-- may fetch by itself.
requirementPattern :: Regex
requirementPattern =
  regex
    "^[A-Za-z0-9][A-Za-z0-9._-]*(?:\\[[A-Za-z0-9._, -]*\\])?[ \\t]*(?:(?:===?|[<>!~]=?)[ \\t]*[A-Za-z0-9.*+!_-]+\
    \(?:,[ \\t]*(?:===?|[<>!~]=?)[ \\t]*[A-Za-z0-9.*+!_-]+)*)?(?:;[A-Za-z0-9._<>=!~\"' ()-]*)?$"

-- | Whether a line is one requirement pip may fetch.
isRequirement :: Text -> Bool
isRequirement line = matches requirementPattern line

-- | A line up to its comment: a @#@ at the line's start or after a blank.
uncommented :: Text -> Text
uncommented line
  | T.null line = line
  | otherwise = case T.breakOn "#" line of
      (before, rest)
        | T.null rest -> line
        | T.isPrefixOf "#" line -> ""
        | maybe False isSpace (snd <$> T.unsnoc before) -> before
        -- a # in the middle of a word is part of it, as pip reads one
        | otherwise -> before <> T.cons '#' (uncommented (T.drop 1 rest))
  where
    _ = ()

-- | The plain requirement lines of a @requirements.txt@: options, addresses
-- and local paths are left out.
requirementLines :: Text -> [Text]
requirementLines text =
  [ line
  | raw <- T.lines text
  , let line = T.strip (uncommented raw)
  , not (T.null line)
  , not (T.isPrefixOf "-" line)
  , isRequirement line
  ]

-- | The string items of a TOML array such as @dependencies = [...]@ in
-- @[project]@: enough for @pyproject.toml@, not a TOML parser. Items of
-- other shapes are read as they stand and left to the requirement check.
tomlArray :: Text -> Text -> Text -> [Text]
tomlArray text table key = itemsOf rest
  where
    rest :: [Text]
    rest = drop 1 (dropWhile (not . isHeader) (map T.strip (T.lines text)))
    isHeader :: Text -> Bool
    isHeader line = line == "[" <> table <> "]"
    itemsOf :: [Text] -> [Text]
    itemsOf body = case concatMap afterKey (takeWhile isKey body) of
      (start : _) -> quotedItems (T.dropWhile (/= '[') start)
      [] -> []
    isKey line =
      let stripped = T.strip line
          (keyName, rest') = T.breakOn "=" stripped
       in T.strip keyName == key && T.isPrefixOf "[" (T.strip (T.drop 1 rest'))
    afterKey line = [T.strip (T.drop 1 (snd (T.breakOn "=" line)))]

-- | The items of a TOML array's text, each its string as quoted.
quotedItems :: Text -> [Text]
quotedItems = go
  where
    go t = case T.uncons (T.dropWhile (\c -> c == ',' || isSpace c) t) of
      Just ('[', rest) -> go rest
      Just (q, rest)
        | q == '"' || q == '\'' -> case T.breakOn (T.singleton q) rest of
            (item, more)
              | T.null more -> [item]
              | otherwise -> item : go (T.drop 1 more)
      _ -> []

-- | Whether the project's files set pytest up: the word in
-- @pyproject.toml@ or @requirements.txt@, or a configuration file there.
pytestWanted :: Maybe Text -> Maybe Text -> Bool -> Bool
pytestWanted pyproject requirements hasConfig =
  maybe False (T.isInfixOf "pytest") pyproject
    || maybe False (T.isInfixOf "pytest") requirements
    || hasConfig

-- | The Python minor @requires-python@ asks for, as the closest toolchain
-- of the image is picked.
pythonMinor :: Maybe Text -> Int
pythonMinor pyproject = fromMaybe 0 (pyproject >>= minorOf)
  where
    minorOf py = case filter (T.isInfixOf "requires-python") (T.lines py) of
      (line : _) ->
        let after3 = T.breakOnEnd "3." line
         in case after3 of
              (_, rest) ->
                let minor = T.takeWhile (\c -> c >= '0' && c <= '9') (T.dropWhile (\c -> c < '0' || c > '9') rest)
                 in if T.null minor then Nothing else readInt minor
      [] -> Nothing
    readInt = readInt' . T.unpack
    readInt' s = case reads s of [(n, "")] -> Just n; _ -> Nothing
