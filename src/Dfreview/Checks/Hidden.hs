-- | REF-HIDDEN: text in the delivery report that a reader does not see.
-- Each finding becomes a failing check that names the line and describes the
-- construct; the hidden words themselves are never copied into the report.
module Dfreview.Checks.Hidden (hiddenFindings, hiddenChecks) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..), lineFinding)
import Dfreview.Config.Rules (Rules)
import Dfreview.Markdown (Hidden (..), hidden, ownText)
import Dfreview.Text (cut)
import Dfreview.Types.Check (Check)
import Dfreview.Types.Milestone (Context (..), ReportComment (..))

-- | One failing check for each piece of text the reader does not see.
hiddenFindings :: Rules -> [Hidden] -> [Check]
hiddenFindings rules = map one
  where
    one finding = lineFinding rules "REF-HIDDEN" (hiddenLine finding) (" holds " <> describe (hiddenWhat finding) <> ".")

-- | What was found, as a description of the construct: one line, never the
-- words it hides.
describe :: Text -> Text
describe what =
  let line = T.unwords (T.words what)
   in if T.null line then "hidden text" else cut 120 line

-- | The hidden-text findings of every delivery comment.
hiddenChecks :: CheckInput -> [Check]
hiddenChecks input =
  hiddenFindings
    (inputRules input)
    ( concat
        [ hidden (ownText (reportBody comment))
        | comment <- contextDelivery (inputContext input)
        ]
    )
