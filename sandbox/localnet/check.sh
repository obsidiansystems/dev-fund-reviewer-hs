#!/usr/bin/env bash
# Run the LocalNet check (check.ts) on the test host, as root, from a checkout of the bot repository.
# It needs what integration.sh needs, plus the pinned LocalNet version the check's grant states,
# pulled with sandbox/localnet/pull.sh. Takes about five minutes.
#
#   sandbox/localnet/check.sh
set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
REPO=$(cd "$HERE/../.." && pwd)
NODE=${NODE:-node}
export DFREVIEW_RUN=1
export DFREVIEW_SANDBOX_DIR=${DFREVIEW_SANDBOX_DIR:-/srv/dfreview/sandbox/sessions}
export DFREVIEW_CACHE=${DFREVIEW_CACHE:-/srv/dfreview/sandbox/cache}
export DFREVIEW_WS_HELPER=${DFREVIEW_WS_HELPER-$REPO/sandbox/host/dfr-sbx-ws}
mkdir -p "$DFREVIEW_SANDBOX_DIR"
cd "$REPO"
exec "$NODE" sandbox/localnet/check.ts
