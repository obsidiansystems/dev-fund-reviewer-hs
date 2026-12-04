-- | STUB
module Dfreview.Grantees (resolveGrantees) where

import Data.Text (Text)
import Dfreview.GitHub (Comment, GitHub, Issue)
import Dfreview.Types.Milestone (Spec)
import Dfreview.Types.People (FundLists)
import Dfreview.Types.State (BotState)

-- | The grantee set of a milestone issue, as logins in lower case.
resolveGrantees :: GitHub -> FundLists -> BotState -> Spec -> Issue -> [Comment] -> IO [Text]
resolveGrantees = error "stub"
