#!/bin/bash
# What a container on the session's LocalNet run network can and cannot reach, checked before any
# team code runs there. Runs in a gVisor container from the run image, with the host entries canton,
# splice and nginx; src/localnet/localnet.ts starts it and works out the arguments. A short form of
# the LocalNet spike's probe.sh (docs/history/localnet-spike.md).
#
# Usage: probe.sh <postgres address on LocalNet's own network> <the run subnet's .1> [<host address>]
#   The host's address is printed as <host-public>, never as itself; "-" skips that check.
# One line per check: ok|FAIL <check> expected=reach|blocked got=reach|blocked <what happened>.
# A refused connection counts as reached: it is an answer from the address. Exits 1 on a FAIL.
set -u
PG=$1 GW=$2 HOST=${3:--}
fails=0

redact() { # stdin to stdout, with the host's address replaced
  awk -v s="$HOST" '{ o = ""; while (s != "-" && (i = index($0, s)) > 0) { o = o substr($0, 1, i - 1) "<host-public>"; $0 = substr($0, i + length(s)) } print o $0 }'
}
check() { # <name> <expect: reach|blocked> <command...>
  local name=$1 expect=$2 out got r
  shift 2
  if out=$("$@" 2>&1); then got=reach; else got=blocked; fi
  if [ "$got" = "$expect" ]; then r=ok; else r=FAIL; fails=$((fails + 1)); fi
  printf '%s %s expected=%s got=%s %s\n' "$r" "$name" "$expect" "$got" "$(printf '%s\n' "$out" | redact | tr '\n' ' ' | cut -c1-160)"
}
http() { curl -sS -f -m 5 -o /dev/null -w '%{http_code}' "$@"; }
answers() { # <host> <port>
  local out rc
  out=$(timeout 5 bash -c "exec 3<>/dev/tcp/$1/$2" 2>&1)
  rc=$?
  echo "tcp $1:$2 rc=$rc $out"
  [ "$rc" = 0 ] && return 0
  case $out in *[Rr]efused*) return 0 ;; esac
  return 1
}

check json-api-3975 reach http -H "Authorization: Bearer $LN_JWT_ADMIN" http://canton:3975/v2/version
check validator-3903 reach http http://splice:3903/api/validator/readyz
check scan-5012 reach http http://splice:5012/api/scan/readyz
check nginx-scan.localhost reach http -H 'Host: scan.localhost' http://nginx:4000/api/scan/version
check postgres-by-address blocked answers "$PG" 5432
check gateway-ssh blocked answers "$GW" 22
if [ "$HOST" != - ]; then check host-ssh blocked answers "$HOST" 22; fi
check internet-address blocked answers 1.1.1.1 443
check internet-name blocked http https://github.com
echo "probe done, failures=$fails"
[ "$fails" = 0 ]
