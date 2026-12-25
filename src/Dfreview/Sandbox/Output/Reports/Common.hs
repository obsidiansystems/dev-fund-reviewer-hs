-- | What the readers of the runners' reports share: the report of a failed
-- test, and cutting a runner's output into its parts.
module Dfreview.Sandbox.Output.Reports.Common
  ( Report (..)
  , ofOne
  , parts
  , startsWith
  ) where

import Data.Text (Text)
import Data.Text qualified as T

-- | What a log says of a failed test, or of several that failed with the
-- same error.
data Report = Report
  { reportTests :: Int
  -- ^ How many failed tests it reports.
  , reportLines :: [Text]
  -- ^ Its lines, without the one that names the test.
  }
  deriving stock (Eq, Show)

-- | The report of one failed test, from its lines.
ofOne :: [Text] -> Report
ofOne ls = Report{reportTests = 1, reportLines = ls}

-- | Each line that starts a part of a runner's output, with the lines
-- after it up to the next that starts one.
parts :: (Text -> Bool) -> [Text] -> [(Text, [Text])]
parts starts ls = case dropWhile (not . starts) ls of
  [] -> []
  line : rest ->
    let (body, more) = break starts rest
     in (line, body) : parts starts more

-- | Whether a line starts with some words, however far it is indented.
startsWith :: Text -> Text -> Bool
startsWith key line = key `T.isPrefixOf` T.stripStart line
