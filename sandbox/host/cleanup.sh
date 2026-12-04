#!/usr/bin/env bash
# Remove what this package put on the test host. Run as root.
#
#   sandbox/host/cleanup.sh sessions   every session's LocalNet, containers, networks and workspaces
#                                      now, whatever their deadline; logs and manifests stay
#   sandbox/host/cleanup.sh all        also the units, the egress network and its rules, the
#                                      images and the Nix volume, the runtime runsc-dfr-kvm and
#                                      the work area (logs included)
#
# It leaves gVisor itself, dfreview.slice, the pulled LocalNet images and compose
# trees (sandbox/localnet/pull.sh), and anything else without the dfr-sbx prefix
# or a session's LocalNet label.
set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
REPO=$(cd "$HERE/../.." && pwd)
# shellcheck source=lib.sh
. "$HERE/lib.sh"
WORK=${DFREVIEW_WORK:-/srv/dfreview/sandbox}
NIX_IMAGE=nixos/nix@sha256:f159a58f390677f41e8e900a74b6e2f9c7f27b364122ae6acf7a652ce6c551c0

sessions() {
  # a session's LocalNet first: its database is in the session's workspace
  "${NODE:-node}" "$REPO/src/localnet/reap.ts" --all || echo "the LocalNet reaper left something; see above" >&2
  docker ps -a --filter label=dfreview.session --format '{{.ID}} {{.Names}}' | while read -r id name; do
    if [[ $name == dfr-sbx-* ]]; then docker rm -f "$id" >/dev/null; echo "removed container $name"; fi
  done
  docker network ls --filter label=dfreview.session --format '{{.ID}} {{.Name}}' | while read -r id name; do
    if [[ $name == dfr-sbx-s* ]]; then docker network rm "$id" >/dev/null; echo "removed network $name"; fi
  done
  for d in "$WORK"/sessions/dfr-sbx-s*; do
    [ -d "$d" ] || continue
    if [ -e "$d/ws.img" ] || findmnt -rn "$d/w" >/dev/null 2>&1; then "$HERE/dfr-sbx-ws" destroy "$d"; fi
    rm -rf "$d/w" "$d/cid" "$d/logs/proxy-conf/proxy.pem"
  done
  echo "sessions clean"
}

all() {
  sessions
  for u in dfr-sbx-reap.timer dfr-sbx-reap.service dfr-sbx-egress.service; do
    if [ -e "/etc/systemd/system/$u" ]; then systemctl disable --now "$u" 2>/dev/null || true; rm -f "/etc/systemd/system/$u"; echo "removed $u"; fi
  done
  systemctl daemon-reload
  "$REPO/sandbox/egress/network.sh" down
  for repo in dfreview-run dfreview-proxy; do
    docker image ls "$repo" --format '{{.Repository}}:{{.Tag}}' | while read -r t; do docker rmi "$t" >/dev/null && echo "removed image $t"; done
  done
  if docker image inspect "$NIX_IMAGE" >/dev/null 2>&1; then docker rmi "$NIX_IMAGE" >/dev/null; echo "removed $NIX_IMAGE"; fi
  docker volume ls -q --filter label=dfreview.owner=dfr-sbx | while read -r v; do docker volume rm "$v" >/dev/null && echo "removed volume $v"; done
  if jq -e '.runtimes["runsc-dfr-kvm"]' /etc/docker/daemon.json >/dev/null 2>&1; then
    edit_daemon_json 'del(.runtimes["runsc-dfr-kvm"])'
  fi
  # last: the checkout this script runs from may be inside the work area
  cd /
  rm -rf "$WORK"
  echo "removed $WORK"
}

case ${1:-} in
  sessions) sessions ;;
  all) all ;;
  *) sed -n '2,12p' "$0"; exit 2 ;;
esac
