#!/usr/bin/env bash
# Remove what a crashed orchestrator left behind: the LocalNets, containers and
# networks of sessions whose deadline passed more than MARGIN seconds ago, their
# loop mounted workspaces, their workspace files and the proxy's throwaway key. Logs and manifests stay.
# It touches only resources labelled dfreview.session (sandbox.ts and
# src/localnet/localnet.ts set the label on everything they create) and session
# directories named dfr-sbx-s*. LocalNet goes first: its database is in the workspace.
#
#   sandbox/host/reap.sh [--dry-run]
#
# docs/sandbox.md shows a systemd timer that runs it every 5 minutes.
set -euo pipefail

ROOT=${DFREVIEW_SANDBOX_DIR:-/srv/dfreview/sandbox/sessions}
MARGIN=${DFREVIEW_REAP_MARGIN:-900}
HERE=$(cd "$(dirname "$0")" && pwd)
NODE=${NODE:-node}
dry=0
[ "${1:-}" = --dry-run ] && dry=1
now=$(date +%s)
do_() { if [ $dry = 1 ]; then echo "would run: $*"; else "$@"; fi; }

# LocalNet's containers, volumes and networks (labelled dfreview.role=localnet), by the same deadline
if command -v "$NODE" >/dev/null; then
  if [ $dry = 1 ]; then DFREVIEW_REAP_MARGIN=$MARGIN "$NODE" "$HERE/../../src/localnet/reap.ts" --dry-run
  else DFREVIEW_REAP_MARGIN=$MARGIN "$NODE" "$HERE/../../src/localnet/reap.ts" || echo "the LocalNet reaper left something; see above" >&2; fi
else
  echo "no $NODE: LocalNets past their deadline are not removed (set NODE to Node 22.18 or newer)" >&2
fi

expired() { [[ $1 =~ ^[0-9]+$ ]] && [ $((now - $1)) -gt "$MARGIN" ]; }

declare -A dead
while read -r id name session deadline; do
  [ -n "$id" ] || continue
  # only this package's containers, whatever else carries the label
  [[ $name == dfr-sbx-* ]] || continue
  if expired "$deadline"; then
    dead[$session]=1
    echo "container $id of session $session, deadline $(date -d @"$deadline" -Is)"
    do_ docker rm -f "$id" >/dev/null
  fi
done < <(docker ps -a --filter label=dfreview.session --format '{{.ID}} {{.Names}} {{.Label "dfreview.session"}} {{.Label "dfreview.deadline"}}')

while read -r id; do
  [ -n "$id" ] || continue
  read -r name session deadline < <(docker network inspect -f '{{.Name}} {{index .Labels "dfreview.session"}} {{index .Labels "dfreview.deadline"}}' "$id")
  [[ $name == dfr-sbx-s* ]] || continue
  if expired "$deadline"; then
    dead[$session]=1
    echo "network $id of session $session"
    do_ docker network rm "$id" >/dev/null || true
  fi
done < <(docker network ls -q --filter label=dfreview.session)

# workspaces of sessions that are gone: no container left and the directory older than the margin
if [ -d "$ROOT" ]; then
  for d in "$ROOT"/dfr-sbx-s*; do
    [ -d "$d" ] || continue
    s=${d##*/dfr-sbx-}
    [ -z "$(docker ps -aq --filter "label=dfreview.session=$s")" ] || continue
    [ $((now - $(stat -c %Y "$d"))) -gt "$MARGIN" ] || [ -n "${dead[$s]:-}" ] || continue
    if [ -e "$d/ws.img" ] || findmnt -rn "$d/w" >/dev/null 2>&1; then
      echo "loop workspace of $s"
      do_ "$HERE/dfr-sbx-ws" destroy "$d"
    fi
    if [ -d "$d/w" ]; then
      echo "workspace files of $s"
      do_ rm -rf "$d/w" "$d/cid"
    fi
    # the proxy's throwaway certificate and key, which a closed session removes itself
    if [ -e "$d/logs/proxy-conf/proxy.pem" ]; then do_ rm -f "$d/logs/proxy-conf/proxy.pem"; fi
  done
fi
