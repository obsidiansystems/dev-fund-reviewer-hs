-- | The scripts of a Daml package on a Canton sandbox.
--
-- @dpm test@ runs a package's scripts on a ledger in memory, with no Canton
-- node. A run that the model asks for can run them on a sandbox instead: a
-- single participant without Splice, which starts in the run's own container
-- and ends with it. As in @dpm test@, time stands still until a script moves
-- it.
module Dfreview.Sandbox.Plan.DamlScript
  ( scriptsCommand
  , scriptsRun
  , sandboxStarted
  , sandboxNotStarted
  ) where

import Data.Text (Text)
import Dfreview.Sandbox.Plan.Common (chain)

-- | The commands in the package's folder, as the comment shows them: its
-- build, the sandbox and its scripts.
scriptsCommand :: Text
scriptsCommand = chain ["dpm build", "{ " <> sandbox <> " & }", scripts]

-- | The same commands as they run. Their exit code is that of the scripts.
-- The build starts with an empty @.daml\/dist@, so that the one DAR there is
-- the one it has just made, whatever the repository holds. The scripts wait
-- until the sandbox has written its ports to a file, which it does once it is
-- ready, and do not run when it has not done so after two minutes.
scriptsRun :: Text
scriptsRun =
  chain
    [ "rm -rf .daml/dist"
    , "dpm build"
    , "{ " <> sandbox <> " --canton-port-file /tmp/sandbox.json > /tmp/sandbox.log 2>&1 & }"
    , "{ " <> ready <> " || { echo '" <> sandboxNotStarted <> "'; cat /tmp/sandbox.log; false; }; }"
    , "echo '" <> sandboxStarted <> "'"
    , scripts
    ]
  where
    ready = "timeout 120 sh -c 'until [ -s /tmp/sandbox.json ]; do sleep 1; done'"

-- | The command that starts the sandbox, whose Ledger API is on port 6865.
sandbox :: Text
sandbox = "dpm sandbox --static-time"

-- | The command that uploads the package's DAR to the sandbox and runs every
-- script in it that takes no argument.
scripts :: Text
scripts =
  "dpm script --all --static-time --ledger-host localhost --ledger-port 6865"
    <> " --upload-dar true --dar .daml/dist/*.dar"

-- | The lines of a run's log that say whether its sandbox started, which
-- "Dfreview.Sandbox.Output" reads.
sandboxStarted, sandboxNotStarted :: Text
sandboxStarted = "[dfreview] the sandbox started"
sandboxNotStarted = "[dfreview] the sandbox did not start"
