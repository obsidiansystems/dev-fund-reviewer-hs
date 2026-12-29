-- | The command @daml@ for a script of a delivered repository.
--
-- The run image has Daml's @dpm@ and not the older @daml@ assistant, which
-- the scripts of a project on SDK 3 can still call. @dpm@ has most commands
-- of the assistant under the same names, and those that generate JavaScript
-- and Java code under names of one word. So phase 2 makes a small @daml@
-- that hands its words on to @dpm@. A command that @dpm@ does not have, such
-- as @daml start@, is for @dpm@ to refuse.
module Dfreview.Sandbox.Plan.DamlShim (damlShim) where

import Data.Text (Text)
import Dfreview.Sandbox.Plan.Common (withShims, writeLines)

-- | The commands of phase 2 that make @daml@ and put it first on the @PATH@.
damlShim :: [Text]
damlShim = withShims [writeLines "/w/shims/daml" program, "chmod +x /w/shims/daml"]
  where
    program =
      [ "#!/bin/sh"
      , "case \"$1 $2\" in"
      , "  'codegen js' | 'codegen java') language=$2; shift 2; set -- \"codegen-$language\" \"$@\" ;;"
      , "esac"
      , "exec dpm \"$@\""
      ]
