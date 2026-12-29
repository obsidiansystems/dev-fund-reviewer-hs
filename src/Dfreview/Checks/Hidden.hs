-- | REF-HIDDEN: text in the delivery report that a reader does not see.
-- Each finding becomes a failing check that names the line and describes the
-- construct; the hidden words themselves are never copied into the report.
module Dfreview.Checks.Hidden (hiddenChecks) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..), lineFinding)
import Dfreview.Markdown (Hidden (..), hidden, ownText)
import Dfreview.Text (cut)
import Dfreview.Types.Check (Check)
import Dfreview.Types.Milestone (Context (..), ReportComment (..))

-- | What was found, as a description of the construct: one line, never the
-- words it hides.
describe :: Text -> Text
describe what =
  let line = T.unwords (T.words what)
   in if T.null line then "hidden text" else cut 120 line

-- | One failing check for each piece of text of a delivery comment that the
-- reader does not see.
hiddenChecks :: CheckInput -> [Check]
hiddenChecks input =
  [ lineFinding (inputRules input) "REF-HIDDEN" comment line (" holds " <> describe what <> ".")
  | comment <- contextDelivery (inputContext input)
  , Hidden{hiddenLine = line, hiddenWhat = what} <- hidden (ownText (reportBody comment))
  ]
