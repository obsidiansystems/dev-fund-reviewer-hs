-- | The scripts that failed when @dpm script@ ran them on a ledger. It
-- prints a line for each script, and after @FAILURE@ the error in brackets,
-- which starts with the name of its Java class. For some errors the lines
-- under it say where the script stopped.
module Dfreview.Sandbox.Output.Reports.DamlScript
  ( scriptReports
  ) where

import Data.Text (Text)
import Dfreview.Regex (Regex, captures, regex)
import Dfreview.Sandbox.Output.Counts (scriptName)
import Dfreview.Sandbox.Output.Reports.Common (Report, ofOne)

-- | The report of each script that failed: the error on its line, without
-- its class.
scriptReports :: [Text] -> [Report]
scriptReports ls = [ofOne script [failure] | Just [script, failure] <- map (captures failedScript) ls]

-- | The line of a failed script: its module and name, and its error. The
-- bracket after the error stands on the last of the lines under it, if there
-- are any.
failedScript :: Regex
failedScript = regex ("^(" <> scriptName <> ") FAILURE \\((?:[\\w.$]+: )?(.+?)\\)?$")
