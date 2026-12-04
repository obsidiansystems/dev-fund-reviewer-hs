#!/bin/bash
# Test parties, users and Canton Coin on a fresh LocalNet. Runs in a gVisor container from the run
# image on the session's LocalNet run network, with the host entries canton, splice and nginx;
# src/localnet/localnet.ts starts it after LocalNet is attached, and reads what it prints. From
# the LocalNet spike's provision.sh (docs/history/localnet-spike.md).
#
# The tokens come in the environment (LN_JWT_ADMIN, LN_JWT_APP_PROVIDER, LN_JWT_APP_USER, LN_JWT_SV,
# LN_JWT_ALICE, LN_JWT_BOB, LN_JWT_CAROL): HS256 tokens signed with LocalNet's public secret
# "unsafe", so they protect nothing. DARs in /dfr/dars, if any, are uploaded to the app-provider
# participant.
#
# Output, one fact per line, which the runner parses:
#   step <name> <seconds> s at <time>        a step and how long it took
#   try <i> <what> failed at <time>          a call that is retried, such as onboarding during a 429
#   party <name> <id>                        dso, app_provider, app_user, sv, alice, bob, carol
#   synchronizer <id>                        the synchronizer the app-provider party is on
#   balance <name> <amount>                  Canton Coin after the taps
#   dar <file> <sha256> uploaded
#   done <seconds> s
set -euo pipefail

J='Content-Type: application/json'
c() { curl -sS -f -m 30 "$@"; }
now() { date -u +%T.%3N; }
T0=$EPOCHREALTIME
T=$EPOCHREALTIME
step() { awk -v a="$T" -v b="$EPOCHREALTIME" -v n="$1" -v t="$(now)" 'BEGIN { printf "step %s %.2f s at %s\n", n, b - a, t }'; T=$EPOCHREALTIME; }
# <seconds> <what> <command...>: retried every 2 s until it succeeds or the time is used
retry() {
  local budget=$1 what=$2 i=0 start=$EPOCHREALTIME
  shift 2
  while :; do
    i=$((i + 1))
    if "$@"; then return 0; fi
    # on stderr: a retried call's own output is captured by its caller
    echo "try $i $what failed at $(now)" >&2
    awk -v a="$start" -v b="$EPOCHREALTIME" -v m="$budget" 'BEGIN { exit !(b - a < m) }' || return 1
    sleep 2
  done
}
fail() { echo "failed $*"; exit 1; }

# 1. Readiness of every API the steps use.
for u in http://splice:2903/api/validator/readyz http://splice:3903/api/validator/readyz \
         http://splice:4903/api/validator/readyz http://splice:5012/api/scan/readyz \
         http://splice:5014/api/sv/readyz; do
  retry 120 "readiness of $u" c -o /dev/null "$u" || fail "readiness of $u"
done
for p in 2975 3975 4975; do
  retry 120 "readiness of canton:$p" c -o /dev/null -H "Authorization: Bearer $LN_JWT_ADMIN" "http://canton:$p/v2/version" || fail "readiness of canton:$p"
done
step ready

# 2. Ids that already exist: the DSO, the three validator operator parties, the synchronizer.
dso=$(c http://splice:5012/api/scan/v0/dso-party-id | jq -er .dso_party_id) || fail "the DSO party id"
op() { c -H "Authorization: Bearer $2" "http://splice:$1/api/validator/v0/wallet/user-status" | jq -er .party_id; }
app_provider=$(op 3903 "$LN_JWT_APP_PROVIDER") || fail "the app-provider party id"
app_user=$(op 2903 "$LN_JWT_APP_USER") || fail "the app-user party id"
sv=$(op 4903 "$LN_JWT_SV") || fail "the sv party id"
sync=$(c -H "Authorization: Bearer $LN_JWT_ADMIN" "http://canton:3975/v2/state/connected-synchronizers?party=$app_provider" |
  jq -er '.connectedSynchronizers[0].synchronizerId') || fail "the synchronizer id"
echo "party dso $dso"
echo "party app_provider $app_provider"
echo "party app_user $app_user"
echo "party sv $sv"
echo "synchronizer $sync"
step ids

# 3. Wallet users: party, ledger user and wallet in one call to the validator's admin API. The
# validator answers 429 while its participant has no traffic yet ("Traffic balance below reserved
# traffic amount"), so onboarding is retried for up to 3 minutes.
onboard() { c -X POST -H "Authorization: Bearer $LN_JWT_ADMIN" -H "$J" -d "{\"name\":\"$2\"}" "http://splice:$1/api/validator/v0/admin/users" | jq -er .party_id; }
alice=$(retry 180 "onboarding alice" onboard 3903 alice) || fail "onboarding alice"
bob=$(retry 180 "onboarding bob" onboard 2903 bob) || fail "onboarding bob"
echo "party alice $alice"
echo "party bob $bob"
step wallet-users

# 4. Canton Coin from the DevNet faucet (LocalNet founds its DSO with isDevNet = true). The amount
# is in US dollars: the spike's 10000.0 gave 2,000,000 CC at the price Scan reported.
tap() { c -X POST -H "Authorization: Bearer $2" -H "$J" -d "{\"amount\":\"$3\"}" "http://splice:$1/api/validator/v0/wallet/tap" >/dev/null; }
retry 60 "tap app-provider" tap 3903 "$LN_JWT_APP_PROVIDER" 10000.0 || fail "tap app-provider"
retry 60 "tap app-user" tap 2903 "$LN_JWT_APP_USER" 10000.0 || fail "tap app-user"
retry 60 "tap alice" tap 3903 "$LN_JWT_ALICE" 1000.0 || fail "tap alice"
retry 60 "tap bob" tap 2903 "$LN_JWT_BOB" 1000.0 || fail "tap bob"
step taps
balance() { c -H "Authorization: Bearer $3" "http://splice:$2/api/validator/v0/wallet/balance" | jq -er .effective_unlocked_qty | sed "s/^/balance $1 /"; }
balance app_provider 3903 "$LN_JWT_APP_PROVIDER" || fail "the app-provider balance"
balance app_user 2903 "$LN_JWT_APP_USER" || fail "the app-user balance"
balance alice 3903 "$LN_JWT_ALICE" || fail "the alice balance"
balance bob 2903 "$LN_JWT_BOB" || fail "the bob balance"
step balances

# 5. A plain party and a ledger user with actAs and readAs, through the JSON Ledger API.
carol=$(c -X POST -H "Authorization: Bearer $LN_JWT_ADMIN" -H "$J" -d '{"partyIdHint":"carol","identityProviderId":""}' \
  http://canton:3975/v2/parties | jq -er .partyDetails.party) || fail "the party carol"
c -X POST -H "Authorization: Bearer $LN_JWT_ADMIN" -H "$J" http://canton:3975/v2/users -d "$(jq -cn --arg p "$carol" '{
  user: {id: "carol", isDeactivated: false, primaryParty: $p, identityProviderId: "", metadata: {resourceVersion: "", annotations: {}}},
  rights: [{kind: {CanActAs: {value: {party: $p}}}}, {kind: {CanReadAs: {value: {party: $p}}}}]}')" >/dev/null || fail "the user carol"
echo "party carol $carol"
step party-and-user

# 6. DARs the steps need, uploaded to the app-provider participant.
if [ -d /dfr/dars ]; then
  for d in /dfr/dars/*.dar; do
    [ -e "$d" ] || continue
    c -X POST -H "Authorization: Bearer $LN_JWT_ADMIN" -H 'Content-Type: application/octet-stream' \
      --data-binary @"$d" http://canton:3975/v2/packages >/dev/null || fail "the upload of ${d##*/}"
    echo "dar ${d##*/} $(sha256sum "$d" | cut -d' ' -f1) uploaded"
  done
  step dars
fi
awk -v a="$T0" -v b="$EPOCHREALTIME" 'BEGIN { printf "done %.2f s\n", b - a }'
