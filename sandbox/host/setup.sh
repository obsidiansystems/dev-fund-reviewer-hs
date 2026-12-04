#!/usr/bin/env bash
# Set up the test host from zero, one part at a time, or check it. Run as root
# from a checkout of the bot repository.
#
#   sandbox/host/setup.sh check     read only: what is there and what is missing
#   sandbox/host/setup.sh runsc     install gVisor from its dated apt suite, hold the package, register the runtime runsc
#   sandbox/host/setup.sh kvm       register the runtime runsc-dfr-kvm (bare metal with /dev/kvm only)
#   sandbox/host/setup.sh helper    install the disk-cap helper as /usr/local/sbin/dfr-sbx-ws; with
#                                   DFREVIEW_USER=<user>, also a sudoers rule that lets that user run it
#   sandbox/host/setup.sh slice     create dfreview.slice, the CPU and memory cap of all runs
#   sandbox/host/setup.sh network   the egress network and its DOCKER-USER rules; with DFREVIEW_EGRESS_INPUT_DROP=1 or 0, it
#                                   first records whether this host drops what that network sends to the host itself
#   sandbox/host/setup.sh images    build both images and rewrite sandbox/images.json
#   sandbox/host/setup.sh units     install the egress unit and the reaper timer
#   sandbox/host/setup.sh localnet  pull every LocalNet version sandbox/localnet pins (sandbox/localnet/pull.sh)
#   sandbox/host/setup.sh all       every part above, in that order, then check
#   sandbox/host/setup.sh service   the test host service (docs/deploy.md), which is no part of `all`: its settings in
#                                   /etc/dfreview/host.env, from the example, its key, and its unit with the two that
#                                   follow the Fund's pin, each only where the host has none. It prints the key's entry
#                                   for config/test-host.json and starts nothing: sandbox/host/follow-pin.sh does
#
# Never restarts dockerd. Every daemon.json change is backed up, validated and
# applied with `systemctl reload docker` (lib.sh). Firewall rules go into
# DOCKER-USER, and into INPUT only on a host that chose it. docs/sandbox.md
# explains each part.
set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
REPO=$(cd "$HERE/../.." && pwd)
# shellcheck source=lib.sh
. "$HERE/lib.sh"
GVISOR_SUITE=${GVISOR_SUITE:-20261026}
WORK=${DFREVIEW_WORK:-/srv/dfreview/sandbox}

check() {
  local bad=0 v ok u e a
  say() { printf '%-28s %s\n' "$1" "$2"; }
  need() { say "$1" "$2"; [ "$3" = ok ] || bad=1; }
  v=$(uname -r)
  need kernel "$v (gVisor needs 5.6 or newer)" "$(printf '%s\n5.6\n' "${v%%-*}" | sort -V | head -n 1 | grep -qx 5.6 && echo ok)"
  v=$(docker version --format '{{.Server.Version}}' 2>/dev/null || echo none)
  # 26.0.0 has the fix for DNS leaking out of internal networks (GHSA-mq39-4gv4-mvpx)
  need docker "$v (26.0 or newer)" "$(printf '%s\n26.0.0\n' "$v" | sort -V | head -n 1 | grep -qx 26.0.0 && echo ok)"
  need "docker not the snap" "$(snap list docker >/dev/null 2>&1 && echo snap || echo ok)" "$(snap list docker >/dev/null 2>&1 || echo ok)"
  v=$(docker info --format '{{.CgroupDriver}}/v{{.CgroupVersion}}')
  need cgroups "$v (systemd/v2)" "$([ "$v" = systemd/v2 ] && echo ok)"
  v=$(runsc --version 2>/dev/null | head -n 1 || echo none)
  need runsc "$v" "$([ "$v" != none ] && echo ok)"
  # by exact name: runsc-dfr-kvm alone is not the runtime runsc
  v=$(docker_runtimes)
  need "runtime runsc" "$(jq -r 'keys | join(" ")' <<<"$v")" "$(jq -e 'has("runsc")' <<<"$v" >/dev/null && echo ok)"
  say "runtime runsc-dfr-kvm" "$(jq -e 'has("runsc-dfr-kvm")' <<<"$v" >/dev/null && echo registered || echo 'absent (optional; set DFREVIEW_RUNTIME to use it)')"
  # the host's other containers, and LocalNet's, run under the default runtime
  v=$(docker info --format '{{.DefaultRuntime}}')
  need "default runtime" "$v (runc: gVisor is asked for by name)" "$([ "$v" = runc ] && echo ok)"
  say "virtualization" "$(systemd-detect-virt || true); /dev/kvm $([ -c /dev/kvm ] && echo present || echo absent)"
  # every run is in dfreview.slice: with a limit missing, or looser than the one `slice` below writes, the runs
  # together are not capped as docs/sandbox.md says
  IFS=$'\t' read -r ok v <<<"$(slice_report "$(slice_limits dfreview.slice || true)" "$(slice_wanted)")"
  systemctl cat dfreview.slice >/dev/null 2>&1 || { ok=no; v="no unit (setup.sh slice); $v"; }
  need dfreview.slice "$v" "$ok"
  # what `units` installs: the egress unit puts the firewall rules back after a reboot, and the timer runs the
  # reaper, which removes what a session past its deadline left
  for u in dfr-sbx-egress.service dfr-sbx-reap.timer; do
    e=$(systemctl is-enabled "$u" 2>/dev/null || true)
    a=$(systemctl is-active "$u" 2>/dev/null || true)
    ok=$([ "$e" = enabled ] && [ "$a" = active ] && echo ok || true)
    need "unit $u" "${e:-not installed}, ${a:-inactive}$([ -n "$ok" ] || echo ' (setup.sh units)')" "$ok"
  done
  need "network dfr-sbx-egress" "$(docker network inspect -f '{{range .IPAM.Config}}{{.Subnet}}{{end}}' dfr-sbx-egress 2>/dev/null || echo absent)" "$(docker network inspect dfr-sbx-egress >/dev/null 2>&1 && echo ok)"
  v=$(iptables -S DOCKER-USER | grep -c -- '-i dfr-sbx-e' || true)
  need "DOCKER-USER rules" "$v rules on dfr-sbx-e" "$([ "$v" -gt 0 ] && echo ok)"
  # what the egress bridge sends to the host itself is dropped before a rule of INPUT could accept it, so a proxy
  # that is taken over reaches no service of the host: by this host's setting, which the egress unit reads after a
  # reboot too. A host whose owner allows no rule outside DOCKER-USER has set 0, and the line says so; a host with no
  # setting has not chosen, and is not ready
  IFS=$'\t' read -r ok v <<<"$(input_drop_state || true)"
  case $(input_drop_setting) in
    1) need "INPUT drop for dfr-sbx-e" "$v" "$ok" ;;
    0)
      # the rule can be in INPUT all the same, put there by hand or left from another setting, until the next `up`
      # takes it out: where the reader found it, first or not, the line calls it neither set nor left out
      case $v in
        set,* | after\ *) v="present, though this host's setting leaves it out (DFREVIEW_EGRESS_INPUT_DROP=0 in $INPUT_DROP_SETTINGS); the next network.sh up takes it out" ;;
        *) v="${v% (*}; left out by this host's setting (DFREVIEW_EGRESS_INPUT_DROP=0 in $INPUT_DROP_SETTINGS)" ;;
      esac
      say "INPUT drop for dfr-sbx-e" "$v"
      ;;
    *) need "INPUT drop for dfr-sbx-e" "${v% (*}; this host has no setting for it (DFREVIEW_EGRESS_INPUT_DROP=1 setup.sh network sets the rule, now and after each reboot; =0 leaves INPUT alone)" no ;;
  esac
  # 10.231.0.0/16 must be ours alone, and 10.232.0.0/16 for LocalNet's own networks
  v=$(ip -4 route | awk '$1 ~ /^10\.231\./ && $3 !~ /^dfr-sbx-/' | head -n 3)
  need "10.231.0.0/16 free" "${v:-yes}" "$([ -z "$v" ] && echo ok)"
  v=$(ip -4 route | awk '$1 ~ /^10\.232\./ && $3 !~ /^dfrln/' | head -n 3)
  need "10.232.0.0/16 free" "${v:-yes}" "$([ -z "$v" ] && echo ok)"
  # a session's containers are on internal networks, and LocalNet's ports are reset: none publishes a port
  v=$(published_ports) || v="not read: docker ps failed"
  need "published ports" "${v:-none of a dfr- container}" "$([ -z "$v" ] && echo ok)"
  for k in run proxy; do
    id=$(jq -r ".$k.id" "$REPO/sandbox/images.json")
    need "image $k" "$id" "$(docker image inspect "$id" >/dev/null 2>&1 && echo ok)"
  done
  say "free disk ($WORK)" "$(df -h --output=avail "$WORK" 2>/dev/null | tail -n 1 | tr -d ' ')"
  # LocalNet runs only at a version whose tree and images are on the host; one that is not is LOCALNET_FAILED, not a broken host
  for v in $(jq -r '.pinned | keys[]' "$REPO/sandbox/localnet/versions.json"); do
    [ -f "$REPO/sandbox/localnet/$v/images.yaml" ] || continue
    local tree=${DFREVIEW_LOCALNET_DIR:-/srv/dfreview/localnet/bundle}/$v/splice-node/docker-compose/localnet missing=0 img
    for img in $(sed -n 's/^ *image: *//p' "$REPO/sandbox/localnet/$v/images.yaml" | sort -u); do docker image inspect "$img" >/dev/null 2>&1 || missing=$((missing + 1)); done
    if [ -d "$tree" ] && [ "$missing" = 0 ] && diff <(cd "$tree" && find . -type f -print0 | LC_ALL=C sort -z | xargs -0 sha256sum) "$REPO/sandbox/localnet/$v/localnet.sha256sums" >/dev/null; then
      say "LocalNet $v" "pulled"
    else
      say "LocalNet $v" "not pulled ($missing images missing; sandbox/localnet/pull.sh $v)"
    fi
  done
  # the orchestrator must name one in DFREVIEW_WS_HELPER: sessions do not open without a disk cap
  say "workspace helper" "$([ -x /usr/local/sbin/dfr-sbx-ws ] && echo "/usr/local/sbin/dfr-sbx-ws" || echo "not installed (setup.sh helper); as root the orchestrator can use $HERE/dfr-sbx-ws")"
  service_rows
  [ $bad = 0 ] && echo "ready" || { echo "not ready"; return 1; }
}

# What check shows of the test host service, which `service` below sets up and follow-pin.sh starts: its unit, its
# settings, its key and its checkout against the commit the Fund pins. On a host that has the unit, each is held to
# what a host that takes plans has. On one without it, as a host that has only the test environment is, they are
# shown and hold the host to nothing. It only reads, as check does, and uses check's say and need.
service_rows() {
  local row=say e a ok v example at key entry id
  e=$(systemctl is-enabled dfreview-host.service 2>/dev/null || true)
  a=$(systemctl is-active dfreview-host.service 2>/dev/null || true)
  case $e in
    # an older systemd says nothing of a unit it has no file of, a newer one says not-found
    '' | not-found) say "unit dfreview-host.service" "not installed (setup.sh service); without it this host takes no plan" ;;
    *)
      row=need
      ok=$([ "$e" = enabled ] && [ "$a" = active ] && echo ok || true)
      v="$e, ${a:-inactive}"
      # a stop keeps it so until this host is set up for the checkout's commit; else follow-pin.sh starts it
      if [ -z "$ok" ] && [ -e /etc/dfreview/parts-commit ]; then v="$v: stopped until this host is set up for the checkout's commit (/etc/dfreview/parts-commit; docs/deploy.md)"
      elif [ -z "$ok" ]; then v="$v (sandbox/host/follow-pin.sh starts it)"; fi
      need "unit dfreview-host.service" "$v" "$ok"
      ;;
  esac
  # its settings: the runs are in the slice whose limits check holds above, which is also where they are with no such
  # line; the audience is no longer the example's, which no token of the Fund names; and the checkout the service
  # takes plans from is this one, which follow-pin.sh moves, as it is with no such line
  if [ -r "$HOST_SETTINGS" ]; then
    ok=ok
    v=$(host_setting DFREVIEW_CGROUP_PARENT)
    if grep -q '^[[:space:]]*DFREVIEW_CGROUP_PARENT[[:space:]]*=' "$HOST_SETTINGS" && [ "$v" != dfreview.slice ]; then
      ok=
      v="its runs are in ${v:-no slice}, not in dfreview.slice, whose limits this check holds"
    else
      v="its runs are in dfreview.slice"
    fi
    example=$(sed -n 's/^DFREVIEW_HOST_AUDIENCE=//p' "$HERE/dfreview-host.env.example" 2>/dev/null || true)
    if [ -n "$example" ] && [ "$(host_setting DFREVIEW_HOST_AUDIENCE)" = "$example" ]; then
      ok=
      v="$v; DFREVIEW_HOST_AUDIENCE is still the example's, not the Fund's"
    fi
    at=$(host_setting DFREVIEW_HOST_CHECKOUT)
    if [ -n "$at" ] && [ "$(cd "$at" 2>/dev/null && pwd -P)" != "$(cd "$REPO" && pwd -P)" ]; then
      ok=
      v="$v; DFREVIEW_HOST_CHECKOUT names $at, not this checkout, which sandbox/host/follow-pin.sh moves"
    fi
    $row "service settings" "$HOST_SETTINGS: $v" "$ok"
  else
    $row "service settings" "no $HOST_SETTINGS (setup.sh service installs it from the example)" no
  fi
  # its key, read as the service reads it (sandbox/host/key-entry.ts): a file that others than its owner have access
  # to is refused in the service's own words. A review uses a result only under a key the pinned commit lists
  key=$(host_setting DFREVIEW_HOST_KEY_FILE)
  if [ -z "$key" ]; then
    $row "host key" "no key file named: $HOST_SETTINGS sets no DFREVIEW_HOST_KEY_FILE" no
  elif [ ! -e "$key" ]; then
    $row "host key" "no $key (setup.sh service makes it)" no
  elif entry=$("${NODE:-node}" "$REPO/sandbox/host/key-entry.ts" "$key" 2>/dev/null) && id=$(jq -er .id <<<"$entry" 2>/dev/null); then
    v="$key, mode 0$(stat -c %a "$key" 2>/dev/null || stat -f %Lp "$key" 2>/dev/null || echo '?'): the key $id, which config/test-host.json of this checkout"
    if jq -e --arg id "$id" '.keys | any(.id == $id)' "$REPO/config/test-host.json" >/dev/null 2>&1; then
      $row "host key" "$v lists" ok
    else
      $row "host key" "$v does not list: a review uses no result this host signs" no
    fi
  else
    v=$("${NODE:-node}" "$REPO/sandbox/host/key-entry.ts" "$key" 2>&1 >/dev/null | sed -n 's/^key-entry: //p' | head -n 1) || true
    $row "host key" "${v:-$key could not be read as the service reads it}" no
  fi
  # its checkout against the pin, as follow-pin.sh reads both: at the pin and clean, or the line says what it is
  if v=$("$HERE/follow-pin.sh" --check 2>/dev/null); then ok=ok; else ok=; fi
  v=${v#The checkout is }
  $row checkout "${v:-not read: sandbox/host/follow-pin.sh --check said nothing}" "$ok"
  # the timer that runs follow-pin.sh is the operator's choice
  e=$(systemctl is-enabled dfreview-host-follow.timer 2>/dev/null || true)
  a=$(systemctl is-active dfreview-host-follow.timer 2>/dev/null || true)
  case $e in '' | not-found) e='not installed' ;; esac
  if [ "$e" = enabled ] && [ "$a" = active ]; then
    say "follow timer" "on: dfreview-host-follow.timer runs sandbox/host/follow-pin.sh every few minutes"
  else
    say "follow timer" "off ($e, ${a:-inactive}); optional: systemctl enable --now dfreview-host-follow.timer has this host follow the Fund's pin by itself"
  fi
}

runsc_install() {
  if command -v runsc >/dev/null; then
    echo "runsc already installed: $(runsc --version | head -n 1)"
  else
    apt-get update
    apt-get install -y apt-transport-https ca-certificates curl gnupg
    curl -fsSL https://gvisor.dev/archive.key | gpg --dearmor -o /usr/share/keyrings/gvisor-archive-keyring.gpg
    echo "deb [arch=$(dpkg --print-architecture) signed-by=/usr/share/keyrings/gvisor-archive-keyring.gpg] https://storage.googleapis.com/gvisor/releases $GVISOR_SUITE main" > /etc/apt/sources.list.d/gvisor.list
    apt-get update
    # when daemon.json exists, the package's postinst runs `runsc install` and `systemctl reload docker`
    # itself, keeping only an undated daemon.json~: back it up first, and check after it that dockerd and
    # the other containers were left alone
    backup_daemon_json
    docker_snapshot
    apt-get install -y runsc
    apt-mark hold runsc
    docker_unchanged
    runsc --version
  fi
  # without a daemon.json the postinst registers nothing, so Docker may not know the runtime yet
  if docker_runtimes | jq -e 'has("runsc")' >/dev/null; then
    echo "runtime runsc registered"
  else
    edit_daemon_json ".runtimes.runsc = {path: \"$(command -v runsc)\"}"
  fi
}

helper() {
  install -m 0755 -o root -g root "$HERE/dfr-sbx-ws" /usr/local/sbin/dfr-sbx-ws
  echo "installed /usr/local/sbin/dfr-sbx-ws"
  if [ -n "${DFREVIEW_USER:-}" ]; then
    local tmp
    tmp=$(mktemp /etc/sudoers.d/.dfr-sbx-ws.XXXXXX)
    # sudo resets the environment, so the helper keeps its default session root
    echo "$DFREVIEW_USER ALL=(root) NOPASSWD: /usr/local/sbin/dfr-sbx-ws" > "$tmp"
    chmod 0440 "$tmp"
    visudo -cf "$tmp"
    mv "$tmp" /etc/sudoers.d/dfr-sbx-ws
    echo "sudoers: $DFREVIEW_USER may run /usr/local/sbin/dfr-sbx-ws; set DFREVIEW_WS_HELPER='sudo -n /usr/local/sbin/dfr-sbx-ws'"
  else
    echo "a root orchestrator sets DFREVIEW_WS_HELPER=/usr/local/sbin/dfr-sbx-ws; for another user run this with DFREVIEW_USER=<user>"
  fi
}

kvm() {
  if [ "$(systemd-detect-virt || true)" != none ] || [ ! -c /dev/kvm ]; then
    echo "not bare metal with /dev/kvm: keep the default platform (systrap) and the runtime runsc"
    return
  fi
  # measured on the FTP test host: KVM ran go-daml's build and tests in about 27 s, systrap in about 39 s
  edit_daemon_json '.runtimes["runsc-dfr-kvm"] = {path: "/usr/bin/runsc", runtimeArgs: ["--platform=kvm"]}'
  docker info --format '{{range $k, $v := .Runtimes}}{{$k}} {{end}}'
  echo "set DFREVIEW_RUNTIME=runsc-dfr-kvm for the orchestrator"
}

# The limits `slice` writes into the unit, read from this script: "<CPUs> <GiB of memory> <tasks>". check holds the
# host's slice to them, so a change of the unit's lines below changes what check asks for.
slice_wanted() {
  sed -n -e 's/^CPUQuota=\([0-9]*\)00%$/\1/p' -e 's/^MemoryMax=\([0-9]*\)G$/\1/p' -e 's/^TasksMax=\([0-9]*\)$/\1/p' "$0" | tr '\n' ' '
}

slice() {
  if systemctl cat dfreview.slice >/dev/null 2>&1; then echo "dfreview.slice exists"; systemctl cat dfreview.slice; return; fi
  # leaves headroom for the host's other services; size it to the host
  cat > /etc/systemd/system/dfreview.slice <<'EOF'
[Unit]
Description=Milestone Review Bot test runs
[Slice]
CPUQuota=1200%
MemoryMax=40G
MemoryHigh=36G
TasksMax=20000
EOF
  systemctl daemon-reload
  systemctl start dfreview.slice
  systemctl show dfreview.slice -p MemoryMax -p CPUQuotaPerSecUSec -p TasksMax
}

network() {
  # this host's choice for the INPUT rule, when one is given: recorded where network.sh reads it, now and when the
  # egress unit runs it after a reboot. 1 drops what the egress bridge sends to the host itself; 0 leaves INPUT
  # alone, for a host whose owner allows no rule outside DOCKER-USER
  case ${DFREVIEW_EGRESS_INPUT_DROP-} in
    '') ;;
    0 | 1)
      [ -d "$(dirname "$INPUT_DROP_SETTINGS")" ] || install -d -m 0700 "$(dirname "$INPUT_DROP_SETTINGS")"
      { grep -v '^DFREVIEW_EGRESS_INPUT_DROP=' "$INPUT_DROP_SETTINGS" 2>/dev/null || true; echo "DFREVIEW_EGRESS_INPUT_DROP=$DFREVIEW_EGRESS_INPUT_DROP"; } > "$INPUT_DROP_SETTINGS.new"
      mv "$INPUT_DROP_SETTINGS.new" "$INPUT_DROP_SETTINGS"
      echo "recorded DFREVIEW_EGRESS_INPUT_DROP=$DFREVIEW_EGRESS_INPUT_DROP in $INPUT_DROP_SETTINGS"
      ;;
    *) echo "DFREVIEW_EGRESS_INPUT_DROP is 1, to drop what the egress bridge sends to this host itself, or 0, to leave INPUT alone" >&2; return 2 ;;
  esac
  "$REPO/sandbox/egress/network.sh" up
}

units() {
  install -m 0644 "$HERE"/systemd/dfr-sbx-egress.service "$HERE"/systemd/dfr-sbx-reap.service "$HERE"/systemd/dfr-sbx-reap.timer /etc/systemd/system/
  # the units name the checkout under $WORK/repo
  sed -i "s|/srv/dfreview/sandbox/repo|$REPO|" /etc/systemd/system/dfr-sbx-egress.service /etc/systemd/system/dfr-sbx-reap.service
  systemctl daemon-reload
  systemctl enable --now dfr-sbx-egress.service dfr-sbx-reap.timer
}

localnet() {
  local v
  for v in $(jq -r '.pinned | keys[]' "$REPO/sandbox/localnet/versions.json"); do
    if [ -f "$REPO/sandbox/localnet/$v/images.yaml" ]; then "$REPO/sandbox/localnet/pull.sh" "$v"; else echo "LocalNet $v has a bundle pin but no images.yaml; pin it with sandbox/localnet/pull.sh --pin $v"; fi
  done
}

# The test host service (src/host/server.ts), for a host that takes the Fund's plans. Each of its files is made only
# where the host has none, so a second run changes nothing, and what the operator wrote or made stays. Nothing is
# enabled or started: follow-pin.sh starts the service, once the checkout is at the commit the Fund pins.
service() {
  local key u to example new=0 plain='^[A-Za-z0-9/._-]+$'
  # the settings and the units name this checkout by its path, which sed writes into them, where & | and \ mean
  # something of their own, and systemd splits ExecStart= at a blank and reads % and $ in it: from a path with
  # another character they would name another checkout, or none, so nothing is written
  if ! [[ $REPO =~ $plain ]]; then
    echo "setup.sh service: the path of this checkout, $REPO, has a character other than letters, digits and / . _ -, which sed or systemd would read as something else in the settings and the units that name it. Move the checkout to a path without one, such as /srv/dfreview/sandbox/repo, and run this again." >&2
    return 1
  fi
  # its settings: the example's, with this checkout's path, in a file and a folder of root's alone. A file that is
  # there is the operator's, and a link in its place is not written through
  if [ -e "$HOST_SETTINGS" ] || [ -L "$HOST_SETTINGS" ]; then
    echo "$HOST_SETTINGS exists: it is kept"
  else
    [ -d "$(dirname "$HOST_SETTINGS")" ] || install -d -m 0700 "$(dirname "$HOST_SETTINGS")"
    (umask 077 && sed "s|/srv/dfreview/sandbox/repo|$REPO|g" "$HERE/dfreview-host.env.example" > "$HOST_SETTINGS.new")
    mv "$HOST_SETTINGS.new" "$HOST_SETTINGS"
    echo "installed $HOST_SETTINGS from sandbox/host/dfreview-host.env.example, for root alone"
  fi
  # its key, in the file the settings name: made only where nothing is, and never repaired, since others may have read
  # a key that was open to them (key-entry.ts). The entry is what config/test-host.json lists the key as
  key=$(host_setting DFREVIEW_HOST_KEY_FILE)
  if [ -z "$key" ]; then
    echo "$HOST_SETTINGS sets no DFREVIEW_HOST_KEY_FILE: the service does not start without the file of its key" >&2
    return 1
  fi
  "${NODE:-node}" "$REPO/sandbox/host/key-entry.ts" --make "$key"
  # its unit and the two that run follow-pin.sh, with this checkout's path, as `units` writes the others. A unit that
  # is there is kept, as `slice` keeps the slice it finds: it may be the operator's own, or one the operator masked
  for u in "$HERE"/systemd/dfreview-host.service "$HERE"/systemd/dfreview-host-follow.service "$HERE"/systemd/dfreview-host-follow.timer
  do
    to=/etc/systemd/system/${u##*/}
    if [ ! -e "$to" ] && [ ! -L "$to" ]; then
      sed "s|/srv/dfreview/sandbox/repo|$REPO|g" "$u" > "$to.new"
      chmod 0644 "$to.new"
      mv "$to.new" "$to"
      echo "installed $to"
      new=1
    elif sed "s|/srv/dfreview/sandbox/repo|$REPO|g" "$u" | cmp -s - "$to"; then
      echo "$to exists: it is kept"
    else
      echo "$to exists and is not what this checkout installs: it is kept. To install this checkout's, remove it and run setup.sh service again"
    fi
  done
  [ $new = 0 ] || systemctl daemon-reload
  echo
  echo "The test host service is set up, and not started. What is left:"
  example=$(sed -n 's/^DFREVIEW_HOST_AUDIENCE=//p' "$HERE/dfreview-host.env.example")
  if [ "$(host_setting DFREVIEW_HOST_AUDIENCE)" = "$example" ]; then
    echo "  - In $HOST_SETTINGS, DFREVIEW_HOST_AUDIENCE is still the example's: set it to the value of the Fund's variable of that name."
  fi
  echo "  - Add the entry above to \"keys\" of config/test-host.json in the bot repository, by pull request. Until a commit the Fund pins lists it, a review uses no result this host signs."
  echo "  - sandbox/host/follow-pin.sh moves this checkout to the commit the Fund pins and starts the service; run it again after each new pin, or have the host run it every few minutes: systemctl enable --now dfreview-host-follow.timer"
  echo "  - sandbox/host/setup.sh check shows the service, its key and the checkout against the pin. docs/deploy.md (\"The test host\") says what the operator's TLS proxy forwards to the service."
}

mkdir -p "$WORK/sessions"
case ${1:-} in
  check) check ;;
  runsc) runsc_install ;;
  kvm) kvm ;;
  helper) helper ;;
  slice) slice ;;
  network) network ;;
  images) "$REPO/sandbox/nix/build.sh" --out "$REPO/sandbox/images.json" ;;
  units) units ;;
  localnet) localnet ;;
  all) runsc_install; kvm; helper; slice; network; "$REPO/sandbox/nix/build.sh" --out "$REPO/sandbox/images.json"; units; localnet; check ;;
  service) service ;;
  *) sed -n '2,25p' "$0"; exit 2 ;;
esac
