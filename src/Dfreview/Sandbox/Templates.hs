-- | STUB
module Dfreview.Sandbox.Templates (templateCommand, describeTemplates) where

import Data.Text (Text)
import Dfreview.Types.Sandbox (RunTemplate)

-- | The command line of a template with its arguments, or why the arguments are refused.
templateCommand :: RunTemplate -> [Text] -> Either Text Text
templateCommand = error "stub"

-- | What each template runs and which arguments it takes, for the model.
describeTemplates :: Text
describeTemplates = error "stub"
