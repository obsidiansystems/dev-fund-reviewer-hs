-- | What the readers of the runners' reports share: the report of a failed
-- test, and cutting a runner's output into its parts.
module Dfreview.Sandbox.Output.Reports.Common
  ( Report (..)
  , ofOne
  , parts
  , namedParts
  , startsWith
  ) where

import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T

-- | What a log says of a failed test, or of several that failed with the
-- same error.
data Report = Report
  { reportTests :: Int
  -- ^ How many failed tests it reports.
  , reportName :: Maybe Text
  -- ^ The name of the test, or of one of them, as its runner prints it. A go
  -- package that failed with no failed test has none.
  , reportLines :: [Text]
  -- ^ Its lines, without the one that names the test.
  }
  deriving stock (Eq, Show)

-- | The report of one failed test, from its name and its lines.
ofOne :: Text -> [Text] -> Report
ofOne name ls = Report{reportTests = 1, reportName = Just name, reportLines = ls}

-- | Each line that starts a part of a runner's output, with the lines
-- after it up to the next that starts one.
parts :: (a -> Bool) -> [a] -> [(a, [a])]
parts starts ls = case dropWhile (not . starts) ls of
  [] -> []
  line : rest ->
    let (body, more) = break starts rest
     in (line, body) : parts starts more

-- | The 'parts' that start with a line in which the function finds a name,
-- each with that name in the line's place.
namedParts :: (Text -> Maybe Text) -> [Text] -> [(Text, [Text])]
namedParts name ls = [(found, map snd body) | ((Just found, _), body) <- parts (isJust . fst) [(name l, l) | l <- ls]]

-- | Whether a line starts with some words, however far it is indented.
startsWith :: Text -> Text -> Bool
startsWith key line = key `T.isPrefixOf` T.stripStart line
