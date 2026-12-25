#!/bin/sh
# Loopback forwarders and a token endpoint inside a build container that runs a step against LocalNet,
# before the team's commands. It runs inside the container, so it is a shell script and not part of
# dfreview-host (sandbox/README.md).
#
# gVisor keeps loopback inside the sandbox, so "localhost:<port>" cannot reach LocalNet by itself.
# Each forwarder listens on 127.0.0.1 and [::1] and connects to the LocalNet service by the name the
# container's host entries map to its fixed address. nginx routes on the Host header, which a TCP
# forward keeps, so wallet.localhost:2000, scan.localhost:4000 and the others work unchanged.
# Postgres is not forwarded: it is not on the run network.
set -eu

# "forwarders.sh token" answers the one HTTP request on its input, for the token endpoint below
if [ "${1:-}" = token ]; then
  . /dfr/localnet/localnet.env
  read -r _ path _ || exit 0
  length=0
  while read -r header && [ -n "${header%"$(printf '\r')"}" ]; do
    case $(printf %s "$header" | tr A-Z a-z) in content-length:*) length=$(printf %s "$header" | tr -cd 0-9) ;; esac
  done
  # a request left unread resets the connection, and the client loses the answer
  head -c "$length" >/dev/null
  case $path in
    /.well-known/openid-configuration) answer="{\"issuer\":\"$LOCALNET_ISSUER_URL\",\"token_endpoint\":\"$LOCALNET_TOKEN_URL\"}" ;;
    *) answer="{\"access_token\":\"$LOCALNET_ADMIN_TOKEN\",\"token_type\":\"Bearer\",\"expires_in\":86400}" ;;
  esac
  printf 'HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: %s\r\nConnection: close\r\n\r\n%s' "${#answer}" "$answer"
  exit
fi

LOG=${TMPDIR:-/tmp}/forwarders.log
# socat's own messages go to a log, not into the step's output
fw() { # <port> <service>
  socat "TCP4-LISTEN:$1,bind=127.0.0.1,fork,reuseaddr" "TCP4:$2:$1" 2>>"$LOG" &
  socat "TCP6-LISTEN:$1,bind=[::1],ipv6only=1,fork,reuseaddr" "TCP4:$2:$1" 2>>"$LOG" &
}

# participants: gRPC Ledger API, Admin API, JSON Ledger API, gRPC health, for app-user (2),
# app-provider (3) and sv (4)
for p in 2901 2902 2975 2961 3901 3902 3975 3961 4901 4902 4975 4961; do fw "$p" canton; done
# validator APIs (wallet, scan-proxy, admin), Scan, SV app
for p in 2903 3903 4903 5012 5014; do fw "$p" splice; done
# nginx virtual hosts: wallet., ans., json-ledger-api., grpc-ledger-api., scan., sv.localhost
for p in 2000 3000 4000; do fw "$p" nginx; done

# LocalNet has no identity provider. A client that fetches its token with client credentials gets the
# token of LocalNet's admin user here, whatever id and secret it sends, at any path but the one of the
# issuer's metadata
for listen in "TCP4-LISTEN:3980,bind=127.0.0.1" "TCP6-LISTEN:3980,bind=[::1],ipv6only=1"; do
  socat "$listen,fork,reuseaddr" "EXEC:sh $0 token" 2>>"$LOG" &
done

# every listener answers before the team's commands start; the image has bash and no netcat
for p in 2901 2975 3901 3975 4901 4975 2903 3903 4903 5012 5014 2000 3000 4000 3980; do
  i=0
  until bash -c "exec 3<>/dev/tcp/127.0.0.1/$p" 2>/dev/null; do
    i=$((i + 1))
    [ "$i" -lt 100 ] || { echo "[dfreview] the LocalNet forwarder on port $p did not start" >&2; exit 1; }
    sleep 0.1
  done
done
echo "[dfreview] LocalNet forwarders up"
