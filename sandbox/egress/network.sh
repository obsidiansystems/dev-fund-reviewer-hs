#!/usr/bin/env bash
# The shared network that session proxies use to reach the internet, and the
# DOCKER-USER rules that confine it. Run as root on the test host.
#
#   sandbox/egress/network.sh up      create dfr-sbx-egress and (re)apply the rules
#   sandbox/egress/network.sh down    remove the rules and the network
#   sandbox/egress/network.sh show    print the network and the rules
#
# Per-session networks are not made here: src/milestone/sandbox.ts creates one
# internal network per session (10.231.N.0/24, bridge dfr-sbx-N) and removes it.
# Every rule matches only the egress bridge, dfr-sbx-e. The rules do not
# survive a reboot; host/systemd/dfr-sbx-egress.service runs `up` after Docker
# starts. `up` is idempotent.
#
# One more rule is the host's choice, which /etc/dfreview/egress.env records as
# DFREVIEW_EGRESS_INPUT_DROP (sandbox/host/setup.sh network writes it). With 1,
# `up` puts a rule first in INPUT that drops what the bridge sends to the host
# itself, so a proxy that is taken over reaches no service of the host, also
# after a reboot. With 0, for a host whose owner allows no rule outside
# DOCKER-USER, `up` takes that rule out. With no setting, INPUT is left alone.
set -euo pipefail

NET=dfr-sbx-egress
BRIDGE=dfr-sbx-e
SETTINGS=/etc/dfreview/egress.env
SUBNET=${DFREVIEW_EGRESS_SUBNET:-10.231.0.0/24}
# the resolvers named in the proxy configuration; nothing else may be asked
DNS=${DFREVIEW_PROXY_DNS:-1.1.1.1 9.9.9.9}
PRIVATE="0.0.0.0/8 10.0.0.0/8 100.64.0.0/10 127.0.0.0/8 169.254.0.0/16 172.16.0.0/12 192.168.0.0/16 224.0.0.0/3"

rules() {
  echo "-i $BRIDGE -m conntrack --ctstate RELATED,ESTABLISHED -j RETURN"
  for r in $DNS; do
    echo "-i $BRIDGE -d $r/32 -p udp -m udp --dport 53 -j RETURN"
    echo "-i $BRIDGE -d $r/32 -p tcp -m tcp --dport 53 -j RETURN"
  done
  for n in $PRIVATE; do echo "-i $BRIDGE -d $n -j DROP"; done
  echo "-i $BRIDGE -p tcp -m tcp --dport 443 -j RETURN"
  echo "-i $BRIDGE -j DROP"
}

ours() {
  iptables -S DOCKER-USER | sed -n "/ -i $BRIDGE\( \|\$\)/s/^-A DOCKER-USER //p"
}

drop_rules() {
  # delete every DOCKER-USER rule that matches our bridge, whatever its position
  local r
  while read -r r; do
    if [ -n "$r" ]; then eval "iptables -D DOCKER-USER $r"; fi
  done < <(ours)
}

# This host's choice for the INPUT rule: 1, 0, or nothing when the host has made none.
input_drop_setting() {
  if [ -r "$SETTINGS" ]; then sed -n 's/^DFREVIEW_EGRESS_INPUT_DROP=\([01]\)$/\1/p' "$SETTINGS" | tail -n 1; fi
}

input_drop_down() {
  # every copy of the rule, wherever it is
  while iptables -C INPUT -i "$BRIDGE" -j DROP 2>/dev/null; do iptables -D INPUT -i "$BRIDGE" -j DROP; done
}

input_drop_up() {
  # first in INPUT, before a rule there could accept the traffic: left alone when it is first already, else taken
  # out wherever it is and put first
  if [ "$(iptables -S INPUT | grep -m 1 '^-A ')" = "-A INPUT -i $BRIDGE -j DROP" ]; then return; fi
  input_drop_down
  iptables -I INPUT 1 -i "$BRIDGE" -j DROP
}

case ${1:-} in
  up)
    if ! docker network inspect "$NET" >/dev/null 2>&1; then
      docker network create --driver bridge --subnet "$SUBNET" \
        --opt com.docker.network.bridge.name=$BRIDGE \
        --opt com.docker.network.bridge.enable_icc=false \
        --label dfreview.owner=dfr-sbx --label dfreview.role=egress "$NET" >/dev/null
    fi
    drop_rules
    i=1
    while read -r r; do
      eval "iptables -I DOCKER-USER $i $r"
      i=$((i + 1))
    done < <(rules)
    case $(input_drop_setting) in
      1) input_drop_up ;;
      0) input_drop_down ;;
    esac
    "$0" show
    ;;
  down)
    drop_rules
    input_drop_down
    if docker network inspect "$NET" >/dev/null 2>&1; then docker network rm "$NET" >/dev/null; fi
    echo "removed $NET and its rules"
    ;;
  show)
    docker network inspect -f '{{.Name}} {{range .IPAM.Config}}{{.Subnet}}{{end}} internal={{.Internal}}' "$NET" 2>/dev/null || echo "$NET: absent"
    r=$(ours)
    echo "${r:-no DOCKER-USER rules for $BRIDGE}"
    r=$(iptables -S INPUT | grep -- " -i $BRIDGE " || true)
    echo "${r:-no INPUT rule for $BRIDGE}"
    ;;
  *)
    echo "usage: $0 up|down|show" >&2
    exit 2
    ;;
esac
