-- | The planner of Node projects: @npm@, @pnpm@ or Yarn 2+ through
-- corepack, chosen by the lock file and the @packageManager@ field. Phase 1
-- installs the dependencies without running their scripts; phase 2 runs the
-- project's build script, if it has one, and then its tests.
module Dfreview.Sandbox.Plan.Node
  ( nodePlan
  , setupDone
  , buildExited
  ) where

import Data.Aeson (Value (..), eitherDecodeStrict)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Project (ProjectFiles, filesOf, hasFile)

-- | The marker the setup of phase 2 prints before a project's own command.
setupDone :: Text
setupDone = "echo '[dfreview] setup done'"

-- | The marker a Node build's status is printed with, between it and the
-- tests, which run whatever it was.
buildExited :: Text
buildExited = "echo '[dfreview] build exited' $?"

-- | @buildThenTest "npm run build" "npm test"@ runs the build, prints its
-- status, and runs the tests whatever the build was: a project's tests
-- often read what its build writes.
buildThenTest :: Text -> Text -> Text
buildThenTest build test = "{ " <> build <> "; " <> buildExited <> "; } && " <> test

-- | The scripts of @package.json@ as pairs, and its top-level fields. Both
-- are read only where the JSON is an object: any other file plans no run.
packageJsonOf :: Text -> Maybe ([(Text, Value)], [(Text, Text)])
packageJsonOf json = do
  Object obj <- pure (jsonValue json)
  let fields = [(Key.toText k, v) | (k, v) <- KeyMap.toList obj]
  scripts <- case [v | ("scripts", v) <- fields] of
    [Object scriptsObj] ->
      Just [(Key.toText k, v) | (k, String v) <- KeyMap.toList scriptsObj, not (T.null (T.strip v))]
    _ -> Nothing
  pure (fields, scripts)

-- | The JSON text as a value. @package.json@ is read as text so that the
-- planning stays pure; a file that is not one JSON document gives nothing.
jsonValue :: Text -> Value
jsonValue text = case eitherDecodeStrict (TE.encodeUtf8 text) of
  Right value -> value
  Left _ -> Null

-- | The Node major the project's @engines@ asks for, as its own CI sets it
-- up: 24 from 24 on, else 22.
nodeMajor :: [(Text, Value)] -> Int
nodeMajor fields = fromMaybe 0 (do
  Object engines <- lookup "engines" fields
  String v <- lookup "node" (keyPairs engines)
  majorOf (T.strip v))
  where
    keyPairs obj = [(Key.toText k, v) | (k, v) <- KeyMap.toList obj]
    majorOf s =
      let digits = T.takeWhile isDigit (T.dropWhile (\c -> c `elem` (">^~v \t" :: String)) s)
       in if T.null digits then Nothing else readMaybeInt digits

readMaybeInt :: Text -> Maybe Int
readMaybeInt = readMaybeInt' . T.unpack
  where
    readMaybeInt' s = case reads s of [(n, "")] -> Just n; _ -> Nothing

-- | Whether @package.json@ names Yarn 2+ or a release its @.yarnrc.yml@
-- puts on @yarnPath@. Any other spelling of a package manager runs as npm
-- or pnpm.
yarnRelease :: ProjectFiles -> Maybe Text
yarnRelease files = do
  json <- filesOf "package.json" files
  (fields, _) <- packageJsonOf json
  case [v | ("packageManager", v) <- fields] of
    [String manager] | Just version <- yarnOf manager ->
      if takeMajor version >= 2 then Just ("corepack yarn@" <> version) else Nothing
    _ -> yarnPathOf =<< filesOf ".yarnrc.yml" files
  where
    yarnOf m = case T.stripPrefix "yarn@" m of
      Just rest ->
        let version = T.takeWhile (\c -> isDigit c || c == '.' || c == '-') rest
         in if T.null version then Nothing else Just version
      Nothing -> Nothing
    takeMajor v = fromMaybe 0 (readMaybeInt (T.takeWhile isDigit v))
    -- a yarnPath names its release by the file name, as `yarn set version`
    -- writes it: .../yarn-4.1.0.cjs
    yarnPathOf yrc = do
      line <- firstLine (T.isPrefixOf "yarnPath:") yrc
      let value = T.strip (T.drop (T.length ("yarnPath:" :: Text)) line)
          name = T.dropWhileEnd (`elem` ("\"'" :: String)) value
          file = snd (T.breakOnEnd "/" name)
          version = T.takeWhileEnd (\c -> isDigit c || c == '.' || c == '-') (dropSuffix "cjs" (dropSuffix "js" file))
      if T.null version then Nothing else Just ("corepack yarn@" <> version)
    dropSuffix suffix t
      | T.isSuffixOf suffix t = T.dropEnd (T.length suffix) t
      | otherwise = t

firstLine :: (Text -> Bool) -> Text -> Maybe Text
firstLine p text = case filter p (T.lines text) of
  (line : _) -> Just line
  [] -> Nothing

-- | The plan of a Node project, or 'Nothing' when its @package.json@ is
-- missing or unreadable.
nodePlan :: ProjectFiles -> Maybe LangPlan
nodePlan files = do
  json <- filesOf "package.json" files
  (fields, scripts) <- packageJsonOf json
  let testScript = lookup "test" scripts
      -- `npm init` writes a test script that only fails
      hasTest = maybe False (\s -> not (T.isInfixOf "no test specified" s)) testScript
      hasBuild = lookup "build" scripts /= Nothing
      pnpm = hasFile "pnpm-lock.yaml" files || case [v | ("packageManager", v) <- fields] of
        [String m] -> T.isPrefixOf "pnpm@" m
        _ -> False
      tc = nodeToolchain (nodeMajor fields)
  if pnpm
    then pure (pnpmPlan files tc hasTest hasBuild)
    else case yarnRelease files of
      Just yarn -> pure (yarnPlan files yarn tc hasTest hasBuild)
      Nothing -> pure (npmPlan files tc hasTest hasBuild)

-- | pnpm's install: frozen to its lock file when it has one, and never
-- running the scripts of the packages it lays out.
pnpmPlan :: ProjectFiles -> Text -> Bool -> Bool -> LangPlan
pnpmPlan files tc hasTest hasBuild =
  planOf
    (tc <> "corepack pnpm install " <> lock <> " --ignore-scripts --ignore-pnpmfile")
    (prep <> test)
    words_
  where
    lock = if hasFile "pnpm-lock.yaml" files then "--frozen-lockfile" else ""
    shimFor = "mkdir -p /w/shims && export PATH=/w/shims:$PATH && "
    prep = tc <> shimFor <> "corepack pnpm rebuild && corepack pnpm run --if-present prepare && " <> setupDone
    test
      | hasTest && hasBuild = buildThenTest "corepack pnpm run build" "corepack pnpm test"
      | hasTest = "corepack pnpm test"
      | hasBuild = "corepack pnpm run build"
      | otherwise = ""
    words_ = fetchWords "pnpm install" (hasTest, hasBuild)

-- | npm's install: @npm ci@ when a lock file pins the tree, else @npm
-- install@.
npmPlan :: ProjectFiles -> Text -> Bool -> Bool -> LangPlan
npmPlan files tc hasTest hasBuild =
  planOf
    (tc <> "npm " <> verb <> " --ignore-scripts --no-audit --no-fund")
    (prep <> test)
    words_
  where
    verb = if hasFile "package-lock.json" files || hasFile "npm-shrinkwrap.json" files then "ci" else "install"
    prep = tc <> "npm rebuild && npm run --if-present prepare && " <> setupDone
    test
      | hasTest && hasBuild = buildThenTest "npm run build" "npm test"
      | hasTest = "npm test"
      | hasBuild = "npm run build"
      | otherwise = ""
    words_ = fetchWords ("npm " <> verb) (hasTest, hasBuild)

-- | Yarn 2+'s install from its cache; its scripts of packages are skipped
-- in phase 1 and run by @yarn install@ in phase 2.
yarnPlan :: ProjectFiles -> Text -> Text -> Bool -> Bool -> LangPlan
yarnPlan files yarn tc hasTest hasBuild =
  planOf
    (tc <> shimFor <> yarnCmd <> " install " <> lock <> " " <> skip)
    (prep <> test)
    words_
  where
    yarnCmd = if T.isPrefixOf "corepack yarn@" yarn then "corepack yarn" else yarn
    shimFor = "mkdir -p /w/shims && " <> onPath
    onPath = "export PATH=/w/shims:$PATH && "
    lock = if hasFile "yarn.lock" files then "--immutable" else "--no-immutable"
    skip = if T.isPrefixOf "corepack yarn@2." yarn then "--skip-builds" else "--mode=skip-build"
    prep = tc <> onPath <> yarnCmd <> " install " <> lock <> " && " <> setupDone
    test
      | hasTest && hasBuild = buildThenTest (yarnCmd <> " run build") (yarnCmd <> " test")
      | hasTest = yarnCmd <> " test"
      | hasBuild = yarnCmd <> " run build"
      | otherwise = ""
    words_ = fetchWords "yarn install" (hasTest, hasBuild)

-- | The words a Node run's title carries: which install ran, and what of
-- the project ran after it.
fetchWords :: Text -> (Bool, Bool) -> Text
fetchWords install (hasTest, hasBuild) =
  install <> ", then " <> after
  where
    after
      | hasTest && hasBuild = "a build and the tests"
      | hasTest = "the tests"
      | hasBuild = "a build; the project has no test script"
      | otherwise = "no build and no test of the project ran"

-- | One plan out of its two commands.
planOf :: Text -> Text -> Text -> LangPlan
planOf fetch test words_ = LangPlan {langFetch = fetch, langTest = justNonEmpty test, langWords = words_}

justNonEmpty :: Text -> Maybe Text
justNonEmpty "" = Nothing
justNonEmpty t = Just t
