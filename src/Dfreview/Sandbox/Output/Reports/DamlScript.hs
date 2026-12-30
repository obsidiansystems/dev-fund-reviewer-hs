-- | The scripts that failed when @dpm script@ ran them on a ledger, or when
-- @dpm test@ ran them without one. Both print a line for each script. That of
-- @dpm script@ has after @FAILURE@ the error in brackets, which starts with the
-- name of its Java class. For some errors the lines under it say where the
-- script stopped. That of @dpm test@ only says that the script failed, and the
-- errors stand further up. SDK 3.7 prints a line for each file instead, such as
-- @daml\/Main.daml: 1 test failed: pays@, which is not read here.
module Dfreview.Sandbox.Output.Reports.DamlScript
  ( scriptReports
  ) where

import Control.Applicative ((<|>))
import Data.Text (Text)
import Dfreview.Regex (Regex, captures, regex)
import Dfreview.Sandbox.Output.Counts (scriptName, testedScript)
import Dfreview.Sandbox.Output.Reports.Common (Report, ofOne)

-- | The report of each script that failed: the error on its line, without
-- its class, or only the word that it failed.
scriptReports :: [Text] -> [Report]
scriptReports ls = [ofOne script [failure] | Just [script, failure] <- map failed ls]
  where
    failed l = captures failedScript l <|> captures failedTest l

-- | The line of a failed script: its module and name, and its error. The
-- bracket after the error stands on the last of the lines under it, if there
-- are any.
failedScript :: Regex
failedScript = regex ("^(" <> scriptName <> ") FAILURE \\((?:[\\w.$]+: )?(.+?)\\)?$")

-- | The line of a script that failed under @dpm test@: its file and name.
failedTest :: Regex
failedTest = regex ("^(" <> testedScript <> "): (failed|FAILED)(?!\\w)")
