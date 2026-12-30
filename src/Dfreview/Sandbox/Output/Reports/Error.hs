-- | The error in a failed test's report, on one line, as a run's reason
-- quotes it.
--
-- A report ("Dfreview.Sandbox.Output.Reports") holds more than the error:
-- what the test printed, lines of its source and the places of its calls.
-- The runners also mark an error, or put a heading over it, each in its own
-- way.
module Dfreview.Sandbox.Output.Reports.Error
  ( reportError
  , whereItFailed
  ) where

import Data.Char (isSpace)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, matches, regex, regexI, replaceAll)
import Dfreview.Sandbox.Output.Counts.Skip (goPlace)
import Dfreview.Spec.Page (leadOf)

-- | The error that a report's lines give: the first line that says what
-- went wrong, with the two values that an assertion compared. A heading,
-- which ends in a colon, is followed by the lines that it stands over. go
-- test prints what a test logs as it prints its errors, so there the first
-- message of either is taken, one in the test's own file before others, with
-- its further lines.
reportError :: [Text] -> Maybe Text
reportError printed = case dropWhile (null . snd) [(l, wordsOf l) | l <- started] of
  [] -> Nothing
  (line, said) : rest -> Just (T.unwords (said <> concatMap snd (takeWhile (goesOn line) rest)))
  where
    started = fromMaybe printed (find (not . null) [dropWhile (not . matches start) printed | start <- errorStarts])
    -- without what only marks an error, and none of a line that shows a place
    wordsOf l = if matches whereItFailed l || matches groupCall l then [] else T.words (replaceAll errorMark "" l)
    goesOn line (l, said)
      | T.all isSpace l = True
      | matches goPlace line = leadOf l > leadOf line
      | ":" `T.isSuffixOf` T.stripEnd line = leadOf l >= leadOf line && not (null said)
      | otherwise = matches comparedValue l

-- | The lines where an error starts among what the test printed, the surer
-- first: one that pytest or testify marks or a Rust panic's, then a message
-- at a place in a Go test's file, then one at any other place, which can be a
-- helper's error or a logger's line, and last that of a Rust test that
-- returned its error, since a command under test may print a line like it.
errorStarts :: [Regex]
errorStarts =
  [ regex ("^\\s*(?:E\\s|Error: *\\t|" <> panicked <> ")")
  , regex "^\\s*[\\w.-]+_test\\.go:\\d+: "
  , goPlace
  , regex "^\\s*Error: "
  ]

-- | How the line of a Rust panic starts, with the name of its thread.
panicked :: Text
panicked = "thread '.*?panicked at "

-- | What only marks an error at the start of its line: pytest's @E@, the bar
-- of a Python exception group, the key in node's TAP output, the start of a
-- Rust panic's line, the kind and the code that Daml puts before the message of
-- an exception, or the whole of a heading that testify puts first.
errorMark :: Regex
errorMark = regex ("^\\s*(?:E\\s|\\| |error: (?:\\|-$)?|Error: *\\t.*:\\s*$|" <> damlException <> "|" <> panicked <> ")")
  where
    damlException = "Error: User failure: UNHANDLED_EXCEPTION/\\S+ \\(error category \\d+\\): "

-- | A line that shows where a test failed: one of its source, after its
-- number, as vitest and jest print them, one of a stack trace, testify's
-- line of the place or of the test's name, or a Rust panic's place alone,
-- which names the test again. Rust before 1.73 puts the panic's message on
-- that line, which is then read.
whereItFailed :: Regex
whereItFailed = regex ("^\\s*(?:(?:> *)?\\d+ ?\\||at |❯ |(?:Error Trace|Test): *\\t|" <> panicked <> "\\S+:$)")

-- | A line of a Python exception group that is no error: the heading of its
-- traceback, the place of a call or its source.
groupCall :: Regex
groupCall = regex "^\\s*(?:\\+ Exception Group Traceback |\\|  )"

-- | One of the two values that an assertion compared, on a line of its own
-- as cargo, jest, testify, AssertJ and Hamcrest print them. Those that jest
-- prints for node's @assert@, each under a heading of its own, are left out.
comparedValue :: Regex
comparedValue = regexI "^\\s*(?:left|right|expected|actual|received|but)\\b[^:]*: "
