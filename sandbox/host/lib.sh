# Shared by setup.sh, cleanup.sh and follow-pin.sh. Sourced, not run.

# Names and start times of the running containers that are not ours, to prove
# a Docker reload left them alone. On a host where no other container runs,
# grep finds no line and exits 1; under pipefail only its exit 2, an error,
# fails the pipeline.
others_started() {
  docker ps --format '{{.Names}}' | { grep -v '^dfr-' || [ $? = 1 ]; } | sort | while read -r c; do
    docker inspect -f '{{.Name}} {{.State.StartedAt}}' "$c"
  done
}

# A dated copy of /etc/docker/daemon.json, when there is one.
backup_daemon_json() {
  local f=/etc/docker/daemon.json backup
  [ -f "$f" ] || return 0
  backup=$f.bak-dfr-sbx-$(date +%Y%m%d-%H%M%S)
  cp -a "$f" "$backup"
  echo "daemon.json backed up to $backup"
  DFR_BACKUP=$backup
}

# dockerd's PID and the other containers' start times, before something reloads Docker ...
docker_snapshot() {
  DFR_PID=$(systemctl show -p MainPID --value docker)
  DFR_OTHERS=$(others_started)
}

# ... and after it: both must be unchanged.
docker_unchanged() {
  local after
  sleep 2
  after=$(others_started)
  if [ "$DFR_PID" != "$(systemctl show -p MainPID --value docker)" ]; then
    echo "dockerd restarted; this should not happen" >&2
    return 1
  fi
  if [ "$DFR_OTHERS" != "$after" ]; then
    echo "a container's start time changed:" >&2
    diff <(echo "$DFR_OTHERS") <(echo "$after") >&2 || true
    return 1
  fi
  echo "dockerd PID $DFR_PID and the other containers' start times unchanged"
}

# The runtimes Docker has registered, as a JSON object.
docker_runtimes() {
  docker info --format '{{json .Runtimes}}'
}

# Change /etc/docker/daemon.json with a jq filter, never restarting dockerd:
# dated backup, `dockerd --validate`, `systemctl reload docker`, then check
# that dockerd's PID and every other container's start time are unchanged.
edit_daemon_json() {
  local f=/etc/docker/daemon.json filter=$1 new
  [ -f "$f" ] || echo '{}' > "$f"
  DFR_BACKUP=
  backup_daemon_json
  new=$(mktemp /etc/docker/daemon.json.dfr-sbx.XXXXXX)
  jq "$filter" "$f" > "$new"
  if cmp -s "$f" "$new"; then
    echo "daemon.json unchanged"
    rm -f "$new" "$DFR_BACKUP"
    return 0
  fi
  dockerd --validate --config-file "$new"
  docker_snapshot
  chmod 0644 "$new"
  mv "$new" "$f"
  systemctl reload docker
  docker_unchanged
}

# What setup.sh check reads of the host's own state. Each prints what it found and changes nothing.

# The limits of a systemd slice as `systemctl show` gives them, in one line: its CPUs, its memory in bytes and its
# tasks. Each is a number, `none` where the slice sets no limit, or `?` where the value is not one this reads.
# CPUQuotaPerSecUSec is CPU time a second as systemd writes a time span: 12s is 12 CPUs, 500ms half of one, 1min 60.
slice_limits() {
  systemctl show "$1" -p CPUQuotaPerSecUSec -p MemoryMax -p TasksMax 2>/dev/null | awk -F= '
    function span(s,   n, i, part, unit, total) {
      if (s == "infinity") return "none"
      n = split(s, part, " ")
      for (i = 1; i <= n; i++) {
        if (!match(part[i], /^[0-9]+(\.[0-9]+)?/)) return "?"
        unit = substr(part[i], RLENGTH + 1)
        if (!(unit in secs)) return "?"
        total += substr(part[i], 1, RLENGTH) * secs[unit]
      }
      return n ? total : "?"
    }
    function count(s) { return s == "infinity" ? "none" : (s ~ /^[0-9]+$/ ? s : "?") }
    BEGIN {
      secs["us"] = 0.000001; secs["ms"] = 0.001; secs["s"] = 1; secs["min"] = 60; secs["h"] = 3600
      secs["d"] = 86400; secs["w"] = 604800; secs["month"] = 2629800; secs["y"] = 31557600
      cpu = mem = tasks = "?"
    }
    $1 == "CPUQuotaPerSecUSec" { cpu = span($2) }
    $1 == "MemoryMax" { mem = count($2) }
    $1 == "TasksMax" { tasks = count($2) }
    END { print cpu, mem, tasks }
  '
}

# Whether a slice's limits, as slice_limits prints them, hold all runs as the wanted ones do, which come as
# "<CPUs> <GiB of memory> <tasks>": `ok` or `no`, a tab, and both in words. Each limit must be set and none may be
# looser than the wanted one, so a slice sized to a smaller host passes.
slice_report() {
  awk -v have="$1" -v want="$2" '
    function words(i, v) { return i == 1 ? v " CPUs" : (i == 3 ? v " tasks" : (v % 1073741824 == 0 ? v / 1073741824 "G" : v " bytes")) }
    BEGIN {
      split(have, h, " ")
      known = (want ~ /^[0-9]+ [0-9]+ [0-9]+ *$/)
      split(want, w, " ")
      most[1] = w[1]; most[2] = w[2] * 1073741824; most[3] = w[3]
      name[1] = "CPU"; name[2] = "memory"; name[3] = "task"
      ok = known
      for (i = 1; i <= 3; i++) {
        if (h[i] == "none") { part[i] = "no " name[i] " limit"; ok = 0 }
        else if (h[i] !~ /^[0-9]+(\.[0-9]+)?$/) { part[i] = "a " name[i] " limit this could not read"; ok = 0 }
        else { part[i] = words(i, h[i]); if (h[i] + 0 > most[i] + 0) ok = 0 }
      }
      asked = known ? "each set, at most " w[1] " CPUs, " w[2] "G and " w[3] " tasks" : "the limits setup.sh slice writes could not be read from it"
      printf "%s\t%s, %s, %s (%s)\n", (ok ? "ok" : "no"), part[1], part[2], part[3], asked
    }
  '
}

# This host's choice for the INPUT rule that drops what the egress bridge sends to the host itself, as
# sandbox/egress/network.sh reads it from the file `setup.sh network` records it in: 1, 0, or nothing when the host
# has made none.
INPUT_DROP_SETTINGS=/etc/dfreview/egress.env
input_drop_setting() {
  if [ -r "$INPUT_DROP_SETTINGS" ]; then sed -n 's/^DFREVIEW_EGRESS_INPUT_DROP=\([01]\)$/\1/p' "$INPUT_DROP_SETTINGS" | tail -n 1; fi
}

# Whether INPUT drops what the egress bridge sends to the host itself before a rule of INPUT could accept it: `ok` or
# `no`, a tab, and what is there. The whole filter table is read, since a rule of INPUT may hand the packet on. A rule
# that is not bound to another interface by name could accept it when
#   - its target is ACCEPT, or QUEUE or NFQUEUE, where a program decides;
#   - it jumps or goes to a chain that holds such a rule, or one that hands on to such a chain;
#   - it is a rule of INPUT with the target RETURN or a goto, which leave the packet to INPUT's policy, unless that
#     policy is DROP.
# The interface is read where iptables prints it, before the rule's first match and its target, so the words of a
# comment are not taken for it. A target is read after every -j and -g of the rule, so the words of a comment or of a
# log prefix can make a rule count, and cannot hide one that accepts. Whether a rule's other matches, a port or an
# address, hold for what the bridge sends is not asked. A table that iptables does not print whole holds no rule here:
# the chains it left out could accept.
input_drop_state() {
  local table
  table=$(iptables -S 2>/dev/null) || table=
  awk -v bridge=dfr-sbx-e '
    $1 == "-P" && $2 == "INPUT" { policy = $3 }
    $1 == "-A" {
      top = ($2 == "INPUT")
      # INPUT is read as far as the rule
      if (top && (found || $0 == ("-A INPUT -i " bridge " -j DROP"))) { found = 1; next }
      for (i = 3; i < NF && $i != "-m" && $i != "-j" && $i != "-g"; i++) if ($i == "-i" && $(i - 1) != "!" && $(i + 1) != bridge && $(i + 1) !~ /\+$/) next
      if (top) r++
      for (i = 3; i < NF; i++) {
        if ($i != "-j" && $i != "-g") continue
        t = $(i + 1)
        if (t == "ACCEPT" || t == "QUEUE" || t == "NFQUEUE") { if (top) sure[r] = 1; else accepts[$2] = 1 }
        else if (!top) { if (t != "RETURN") callers[t, ++asked[t]] = $2 }
        else { to[r, ++hands[r]] = t; if (t == "RETURN" || $i == "-g") left[r] = 1 }
      }
    }
    END {
      # a chain that hands on to one that could accept could accept too, however many chains lie between
      for (c in accepts) queue[++last] = c
      for (first = 1; first <= last; first++) {
        t = queue[first]
        for (j = 1; j <= asked[t]; j++) if (!(callers[t, j] in accepts)) { accepts[callers[t, j]] = 1; queue[++last] = callers[t, j] }
      }
      for (k = 1; k <= r; k++) {
        hit = sure[k] || (left[k] && policy != "DROP")
        for (j = 1; j <= hands[k] && !hit; j++) if (to[k, j] in accepts) hit = 1
        if (hit) n++
      }
      if (!found) print "no\tabsent (setup.sh network sets it)"
      else if (n) print "no\tafter " n " rule" (n > 1 ? "s" : "") " of INPUT that could accept what the bridge sends (setup.sh network puts it first)"
      else print "ok\tset, before every rule of INPUT that could accept what the bridge sends"
    }
  ' <<<"$table"
}

# The running containers of the bot's, which are named dfr-, with a port the host publishes, three at most. A port
# that an image only exposes shows without an arrow, and is none. It fails when Docker does not list the containers,
# whatever the caller's shell makes of a pipeline: no list is not a list with no port in it.
published_ports() {
  local ps
  ps=$(docker ps --format '{{.Names}} {{.Ports}}') || return 1
  awk '$1 ~ /^dfr-/ && /->/ && ++n <= 3' <<<"$ps"
}

# A setting of the test host service, as its unit reads it from the file systemd takes its environment from
# (sandbox/host/dfreview-host.env.example): the value of the last line that sets it, without the blanks around it and
# the quotes around it. Nothing when no line sets it, or when the file is not there.
HOST_SETTINGS=/etc/dfreview/host.env
host_setting() {
  if [ -r "$HOST_SETTINGS" ]; then
    sed -n "s/^[[:space:]]*$1[[:space:]]*=[[:space:]]*//p" "$HOST_SETTINGS" | tail -n 1 | sed -e 's/[[:space:]]*$//' -e 's/^"\(.*\)"$/\1/' -e "s/^'\(.*\)'\$/\1/"
  fi
}
