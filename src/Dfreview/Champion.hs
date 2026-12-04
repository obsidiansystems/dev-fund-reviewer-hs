-- | STUB
module Dfreview.Champion (findChampions) where

import Data.Text (Text)
import Dfreview.GitHub (GitHub)
import Dfreview.Types.Milestone (Spec)
import Dfreview.Types.People (People)

-- | The milestone's champions: listed reviewers, grantee logins, the spec.
findChampions :: GitHub -> People -> [Text] -> Spec -> IO [Text]
findChampions = error "stub"
