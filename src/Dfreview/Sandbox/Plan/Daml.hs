-- | The planner of Daml projects: @dpm build@ and @dpm test@ at the SDK a
-- project pins. A multi-package project builds all its packages, and runs
-- each package's tests in its own folder, so one package that fails loses
-- no other's result.
module Dfreview.Sandbox.Plan.Daml
  ( damlPlan
  , damlPackages
  , damlSdk
  ) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (firstMatch, regex)
import Dfreview.Sandbox.Plan.Common (LangPlan (..))
import Dfreview.Sandbox.Project (ProjectFiles, filesOf)
import Dfreview.Sandbox.Shell (shellQuote)
import Dfreview.Text (linesOf)

-- | The SDK version a @daml.yaml@ or @multi-package.yaml@ pins.
damlSdk :: ProjectFiles -> Maybe Text
damlSdk files = case filesOf "daml.yaml" files <> filesOf "multi-package.yaml" files of
  Just text -> firstMatch (regex "^[ \\t]*sdk-version:[ \\t]*[\"']?([^\\s\"'#]+)") text
  Nothing -> Nothing

-- | The package folders a @multi-package.yaml@ lists, in block style
-- (@- ./main@) or flow style (@[./a, ./b]@), or nothing when the list is of
-- a shape this reads. Enough for @multi-package.yaml@; not a YAML parser.
damlPackages :: Text -> Maybe [Text]
damlPackages yaml = case dropWhile (not . isStart) (linesOf yaml) of
  (start : rest) -> case T.strip (T.drop (T.length ("packages:" :: Text)) start) of
    flow
      | T.isPrefixOf "[" flow -> flowItems (flow : rest)
      | T.null flow -> blockItems rest
      | otherwise -> Nothing
  [] -> Nothing
  where
    isStart line = T.strip line == "packages:" || T.isPrefixOf "packages: " line

-- | The items of a flow-style list, up to its closing bracket.
flowItems :: [Text] -> Maybe [Text]
flowItems (first : rest) = case T.breakOn "]" joined of
  (inner, close)
    | T.null close -> Nothing
    | otherwise ->
        let items = filter (not . T.null) (map T.strip (T.splitOn "," (T.drop 1 inner)))
         in if all pathOk items then Just (map unquote items) else Nothing
  where
    joined = T.intercalate "\n" (first : rest)
flowItems [] = Nothing

-- | The items of a block-style list: each a dash line, until a line at no
-- indent ends the list.
blockItems :: [Text] -> Maybe [Text]
blockItems = go []
  where
    go acc [] = Just (reverse acc)
    go acc (line : rest)
      | T.null (T.strip line) = go acc rest
      | T.isPrefixOf "-" line =
          let item = T.strip (T.drop 1 line)
           in if pathOk item then go (unquote item : acc) rest else Nothing
      | not (T.isPrefixOf " " line) && not (T.isPrefixOf "\t" line) = Just (reverse acc)
      | otherwise = Nothing

-- | A path of a package: a relative folder with no way out of it.
pathOk :: Text -> Bool
pathOk path =
  not (T.null path)
    && T.all (\c -> c `elem` (['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "./_-")) path
    && not (T.isPrefixOf "/" path)
    && not (T.isInfixOf ".." path)

unquote :: Text -> Text
unquote item
  | Just ('"', rest) <- T.uncons item, Just (inner, '"') <- T.unsnoc rest = inner
  | Just ('\'', rest) <- T.uncons item, Just (inner, '\'') <- T.unsnoc rest = inner
  | otherwise = item

-- | The plan of a Daml project. A project that pins an SDK 2.x builds with
-- the @daml@ assistant, which the run image does not have, so it is not
-- run; everything else builds and tests with @dpm@.
damlPlan :: ProjectFiles -> Text -> Text -> LangPlan
damlPlan files clone prefix =
  case damlSdk files of
    Just sdk | T.isPrefixOf "2." sdk -> notRun
    _ -> case filesOf "multi-package.yaml" files of
      Just multi | any (not . null) (damlPackages multi) -> multiPlan multi
      _ -> singlePlan
  where
    notRun =
      LangPlan
        { langFetch = clone
        , langTest = Just "cd /w/src && true"
        , langWords = "the project pins a Daml SDK 2.x, which the test environment does not run"
        }
    singlePlan =
      LangPlan
        { langFetch = clone
        , langTest = Just (prefix <> "cd /w/src && dpm build && dpm test")
        , langWords = "dpm build and dpm test at the SDK the project pins"
        }
    multiPlan multi =
      let packages = fromMaybe [] (damlPackages multi)
          tests =
            T.intercalate
              " && "
              [ "{ echo '[dfreview] dpm test in " <> p <> "'; (cd " <> shellQuote p <> " && dpm test) || dfr_failed=1; }"
              | p <- packages
              ]
       in LangPlan
            { langFetch = clone
            , langTest =
                Just
                  ( prefix
                      <> "cd /w/src && dpm build --all && dfr_failed=0 && "
                      <> tests
                      <> " && [ \"$dfr_failed\" = 0 ]"
                  )
            , langWords = "dpm build --all, then each package's dpm test"
            }
