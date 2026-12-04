-- | The planner of Rust projects: @cargo fetch@ in phase 1, then @cargo
-- test --offline --workspace -- --show-output@ in phase 2. A toolchain the
-- repository pins by name is installed in phase 1, so phase 2 finds it
-- offline; a toolchain file the planner cannot read as a plain pin is not
-- used.
module Dfreview.Sandbox.Plan.Rust
  ( rustPlan
  , toolchainPin
  , imageRust
  ) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Project (ProjectFiles, filesOf, hasFile)

-- | The run image's own Rust. A @rust-version@ of @Cargo.toml@ newer than
-- this is installed from rustup in phase 1.
imageRust :: Text
imageRust = "1.95.0"

-- | The name of a toolchain: the characters rustup's names have, starting
-- with a letter or digit so that it can be neither @.@, @..@ nor an option
-- of the command line.
validToolchainName :: Text -> Bool
validToolchainName name =
  not (T.null name)
    && T.length name <= 64
    && T.all (\c -> c `elem` allowed) name
    && maybe False (\c -> c `elem` (['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'])) (fst <$> T.uncons name)
  where
    allowed = ['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "._-"

-- | A toolchain name in quotes, as a TOML value writes it.
quotedName :: Text -> Maybe Text
quotedName value = case T.strip value of
  v | T.isPrefixOf "\"" v && T.isSuffixOf "\"" v && T.length v >= 2 -> plain (T.drop 1 (T.dropEnd 1 v))
    | T.isPrefixOf "'" v && T.isSuffixOf "'" v && T.length v >= 2 -> plain (T.drop 1 (T.dropEnd 1 v))
  _ -> Nothing
  where
    plain n = if validToolchainName n then Just n else Nothing

-- | A line up to its comment and its blanks.
lineValue :: Text -> Text
lineValue = T.strip . T.takeWhile (/= '#')

-- | The key of a @key = value@ line of @[toolchain]@, with the rest.
keyValue :: Text -> Maybe (Text, Text)
keyValue line = case T.breakOn "=" line of
  (key, rest)
    | not (T.null rest)
        && T.all (\c -> c `elem` (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "_- \t")) key ->
        Just (T.strip key, T.strip (T.drop 1 rest))
  _ -> Nothing

-- The end of a TOML array of quoted names, closed on its key's line.
nameList :: Text -> Maybe [Text]
nameList inner = mapM quotedName (filter (not . T.null) (map T.strip (T.splitOn "," inner)))

-- | The toolchain a @rust-toolchain@ or @rust-toolchain.toml@ pins, when
-- the file is a plain pin: one name, or a @[toolchain]@ table with
-- @channel@, @components@ and @targets@. It fails closed: a file the
-- reader does not take is never used, since rustup's own reader takes
-- shapes this one does not, among them a @path@ whose folder's binaries
-- rustup would run with the network on.
toolchainPin :: Text -> Maybe (Text, [Text], [Text])
toolchainPin text
  | T.isInfixOf "\\" text = Nothing
  | otherwise = tableOf text
  where
    tableOf :: Text -> Maybe (Text, [Text], [Text])
    tableOf content = case T.lines content of
      [line] -> (\name -> (name, [], [])) <$> quotedName (lineValue line)
      _ -> do
        values <- readKeys (drop 1 (dropWhile (/= "[toolchain]") (T.lines content)))
        channel <- firstOf =<< values "channel"
        let components = fromMaybe [] (values "components")
            targets = fromMaybe [] (values "targets")
        pure (channel, components, targets)

-- | The keys of the @[toolchain]@ table, each read once. An array value
-- spans lines up to its closing bracket.
-- The first of a table's names for a key.
firstOf :: [Text] -> Maybe Text
firstOf (name : _) = Just name
firstOf [] = Nothing

readKeys :: [Text] -> Maybe (Text -> Maybe [Text])
readKeys = go []
  where
    go :: [(Text, [Text])] -> [Text] -> Maybe (Text -> Maybe [Text])
    go acc [] = Just (\k -> lookup k acc)
    go acc (raw : rest)
      | T.null line = go acc rest
      | T.isPrefixOf "[" line = Nothing
      | otherwise = case keyValue line of
          Just (key, value)
            | key == "channel" -> case quotedName value of
                Just name -> go (("channel", [name]) : acc) rest
                Nothing -> Nothing
            | key == "profile" -> case quotedName value of
                Just _ -> go acc rest
                Nothing -> Nothing
            | key == "components" || key == "targets" -> case readArray value rest of
                Just (names, rest') -> go ((key, names) : acc) rest'
                Nothing -> Nothing
            | otherwise -> Nothing
          _ -> Nothing
      where
        line = lineValue raw
    readArray value ls = case T.breakOn "]" value of
      (inner, close)
        | not (T.null close) -> (\names -> (names, T.drop 1 close : ls)) <$> nameList inner
        | otherwise -> case break (T.isInfixOf "]") ls of
            (more, next : after) ->
              let inner' = inner <> " " <> T.intercalate " " more <> " " <> T.takeWhile (/= ']') next
               in (\names -> (names, after)) <$> nameList inner'
            (_, []) -> Nothing

-- | Whether one version is newer than another, by its numbers.
newerThan :: Text -> Text -> Bool
newerThan a b = compareParts (partsOf a) (partsOf b) == GT
  where
    partsOf = map readInt . T.splitOn "."
    readInt t = if T.all digit t && not (T.null t) then readInt' (T.unpack t) else 0
    readInt' s = case reads s of [(n, "")] -> n :: Int; _ -> 0
    digit c = c >= '0' && c <= '9'
    compareParts xs ys = case (xs, ys) of
      (x : xrest, y : yrest)
        | x /= y -> compare x y
        | otherwise -> compareParts xrest yrest
      _ -> compare (sum xs) (sum ys)

-- | The plan of a Rust project: the toolchain prefix, a lock file
-- generated when the repository has none, and the test command with
-- @--show-output@, which shows what each passing test printed, so a test
-- that printed that it skipped is counted.
rustPlan :: ProjectFiles -> LangPlan
rustPlan files =
  LangPlan
    { langFetch = home <> toolchain <> lock <> "cargo fetch"
    , langTest = Just (home <> "cargo test --offline --workspace -- --show-output")
    , langWords = fetchWords
    }
  where
    -- A toolchain file the planner cannot read as a plain pin is not used:
    -- the image's cargo is not rustup and does not read it.
    pin = case filesOf "rust-toolchain" files <> filesOf "rust-toolchain.toml" files of
      Just text -> toolchainPin text
      Nothing -> Nothing
    -- The rust-version of Cargo.toml asks for a newer toolchain where no
    -- toolchain file is.
    wanted
      | Nothing <- pin
      , Just version <- rustVersionOf files
      , newerThan version imageRust =
          Just version
      | otherwise = Nothing
    home = rustupToolchain (maybe imageRust fstOf (pin <> fmap (\v -> (v, [], [])) wanted))
    fstOf (c, _, _) = c
    toolchain = case pin of
      Just (channel, _, _) -> rustInstall channel <> " && "
      Nothing -> case wanted of
        Just version -> "rustup toolchain install --no-self-update --profile minimal " <> version <> " && "
        Nothing -> ""
    rustInstall channel =
      "rustup toolchain install --no-self-update " <> shellSafe channel
    shellSafe = T.filter (\c -> c `elem` (['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "._-"))
    lock = if hasFile "Cargo.lock" files then "" else "cargo generate-lockfile && "
    fetchWords
      | pin /= Nothing = "rustup toolchain install, then cargo fetch and cargo test"
      | otherwise = "cargo fetch, then cargo test with the image's Rust"

versionFile :: Text -> Maybe Text
versionFile cargo = case map T.strip (filter (T.isPrefixOf "rust-version") (T.lines cargo)) of
  (line : _) -> case T.breakOn "=" line of
    (_, rest) | not (T.null rest) -> stripQuotes (T.strip (T.drop 1 rest))
    _ -> Nothing
  [] -> Nothing

-- | The @rust-version@ of the root @Cargo.toml@.
rustVersionOf :: ProjectFiles -> Maybe Text
rustVersionOf files = filesOf "Cargo.toml" files >>= versionFile

stripQuotes :: Text -> Maybe Text
stripQuotes v
  | Just ('"', rest) <- T.uncons v, Just (inner, '"') <- T.unsnoc rest = Just inner
  | Just ('\'', rest) <- T.uncons v, Just (inner, '\'') <- T.unsnoc rest = Just inner
  | otherwise = Just v
