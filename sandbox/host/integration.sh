#!/usr/bin/env bash
# Run the host integration checks (integration.ts) on the test host, as root,
# from a checkout of the bot repository. Takes about five minutes.
#
#   DFREVIEW_RUNTIME=runsc-dfr-kvm sandbox/host/integration.sh
#
# Needs Node 22.18 or newer (NODE), the images of sandbox/images.json, the
# egress network (sandbox/egress/network.sh up) and the runtime. The disk
# check uses the workspace helper, which needs root.
set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
REPO=$(cd "$HERE/../.." && pwd)
NODE=${NODE:-node}
export DFREVIEW_RUN=1
export DFREVIEW_SANDBOX_DIR=${DFREVIEW_SANDBOX_DIR:-/srv/dfreview/sandbox/sessions}
export DFREVIEW_CACHE=${DFREVIEW_CACHE:-/srv/dfreview/sandbox/cache}
export DFREVIEW_WS_HELPER=${DFREVIEW_WS_HELPER-$HERE/dfr-sbx-ws}
mkdir -p "$DFREVIEW_SANDBOX_DIR"
cd "$REPO"
exec "$NODE" sandbox/host/integration.ts
