#!/usr/bin/env bash
# Put one Splice LocalNet version on the test host: its images by digest and the compose tree of its
# release bundle, both checked against the pins in this folder. Run as root on the test host, from a
# checkout of the bot repository. Taken from the LocalNet spike's pull-0.9.4.sh (docs/history/localnet-spike.md).
#
#   sandbox/localnet/pull.sh <version>         pull a pinned version and check it
#   sandbox/localnet/pull.sh --pin <version>   first time only, for a version whose bundle is in
#                                              versions.json: pull its images by tag, then write
#                                              <version>/images.yaml (the digests) and
#                                              <version>/localnet.sha256sums (the tree) for review
#
# The bundle's URL and sha256 are in versions.json; one with another sha256 is refused. Only the
# docker-compose/localnet folder is extracted, into $DFREVIEW_LOCALNET_DIR/<version>/ (default
# /srv/dfreview/localnet/bundle/<version>/), where src/localnet/localnet.ts looks for it. The bundle
# itself is deleted after the check unless KEEP_BUNDLE=1. A pull by tag is never trusted again:
# images are pulled by the name:tag@digest references of images.yaml, which the runner starts with
# --pull never. Log: <that folder>/pull-<UTC time>.log
set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
DIR=${DFREVIEW_LOCALNET_DIR:-/srv/dfreview/localnet/bundle}
pin=0
if [ "${1:-}" = --pin ]; then pin=1; shift; fi
V=${1:-}
[[ $V =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]] || { sed -n '2,18p' "$0"; exit 2; }
url=$(jq -r --arg v "$V" '.pinned[$v].bundle.url // empty' "$HERE/versions.json")
want=$(jq -r --arg v "$V" '.pinned[$v].bundle.sha256 // empty' "$HERE/versions.json")
[ -n "$url" ] && [ -n "$want" ] || { echo "versions.json pins no bundle for $V" >&2; exit 1; }
if [ $pin = 0 ] && { [ ! -f "$HERE/$V/images.yaml" ] || [ ! -f "$HERE/$V/localnet.sha256sums" ]; }; then
  echo "$V has no images.yaml or localnet.sha256sums in $HERE/$V; pin it first with --pin" >&2
  exit 1
fi
B=$DIR/$V
TREE=$B/splice-node/docker-compose/localnet
mkdir -p "$B"
LOG=$B/pull-$(date -u +%Y%m%dT%H%M%SZ).log
exec > >(tee "$LOG") 2>&1
# the tree a running LocalNet reads must not change under it
if [ -n "$(docker ps -q --filter label=dfreview.role=localnet)" ]; then
  echo "LocalNet containers are running; their compose tree would change" >&2
  exit 1
fi
echo "start $(date -u +%FT%T.%3NZ) version $V"
secs() { awk -v a="$1" -v b="$(date +%s.%N)" 'BEGIN { printf "%.1f", b - a }'; }

# A release asset's download URL sometimes answers 5xx while the GitHub API serves the same asset (504s
# on 2026-11-08); the sha256 check that follows holds whichever way the file came. https only, redirects
# included, and time limits: a GET of a release URL hung for minutes that day.
CURL=(curl -fsSL --proto =https --proto-redir =https --connect-timeout 30)
fetch() {
  "${CURL[@]}" --max-time 3600 -o "$2" "$1" && return 0
  [[ $1 =~ ^https://github\.com/([^/]+)/([^/]+)/releases/download/([^/]+)/([^/]+)$ ]] || return 1
  local api=https://api.github.com/repos/${BASH_REMATCH[1]}/${BASH_REMATCH[2]} name=${BASH_REMATCH[4]} rel id
  rel=$("${CURL[@]}" --max-time 60 "$api/releases/tags/${BASH_REMATCH[3]}") || {
    echo "the GitHub API did not give the release either (without a token it answers 60 requests an hour)" >&2
    return 1
  }
  # the asset whose download URL is the pinned one, so no other asset of that name is taken
  id=$(jq -r --arg u "$1" '.assets[]? | select(.browser_download_url == $u) | .id' <<<"$rel" | head -n 1) || return 1
  [[ $id =~ ^[0-9]+$ ]] || { echo "the release lists no asset at $1" >&2; return 1; }
  "${CURL[@]}" --max-time 3600 -H 'Accept: application/octet-stream' -o "$2" "$api/releases/assets/$id" || return 1
  echo "the release download failed; fetched the same asset, $name, through the GitHub API"
}

# 1. The bundle: downloaded unless the file on disk has the pinned sha256, refused on another sha256.
f=$B/${V}_splice-node.tar.gz
if [ -f "$f" ] && [ "$(sha256sum "$f" | cut -d' ' -f1)" = "$want" ]; then
  echo "bundle on disk, sha256 matches the pin"
  got=$want
else
  t=$(date +%s.%N)
  fetch "$url" "$f.part"
  echo "bundle downloaded in $(secs "$t") s, $(stat -c %s "$f.part") bytes"
  got=$(sha256sum "$f.part" | cut -d' ' -f1)
  # a file with another sha256 never takes the bundle's name
  if [ "$got" != "$want" ]; then
    rm -f "$f.part"
    echo "bundle sha256 $got is not the pinned $want; not extracting" >&2
    exit 1
  fi
  mv "$f.part" "$f"
fi
echo "bundle sha256 $got"

# 2. The compose tree: only docker-compose/localnet, replaced as a whole, owned by root: as root, tar would
# keep the archive's owner (uid 1001), which on a shared host is some other user's
t=$(date +%s.%N)
rm -rf "$B/splice-node"
tar --no-same-owner -xzf "$f" -C "$B" splice-node/docker-compose/localnet
sums=$(cd "$TREE" && find . -type f -print0 | LC_ALL=C sort -z | xargs -0 sha256sum)
echo "extracted the compose tree in $(secs "$t") s: $(printf '%s\n' "$sums" | wc -l) files, $(du -sk "$TREE" | cut -f1) KB"
if [ $pin = 1 ]; then
  mkdir -p "$HERE/$V"
  printf '%s\n' "$sums" >"$HERE/$V/localnet.sha256sums"
  echo "wrote $HERE/$V/localnet.sha256sums"
else
  if ! diff <(printf '%s\n' "$sums") "$HERE/$V/localnet.sha256sums" >/dev/null; then
    diff <(printf '%s\n' "$sums") "$HERE/$V/localnet.sha256sums" | head -n 20 >&2 || true
    echo "the extracted tree is not the pinned one ($HERE/$V/localnet.sha256sums)" >&2
    exit 1
  fi
  echo "the tree matches $HERE/$V/localnet.sha256sums"
fi
if [ "${KEEP_BUNDLE:-0}" != 1 ]; then rm -f "$f"; echo "deleted the bundle (KEEP_BUNDLE=1 keeps it)"; fi

# 3. The images.
t0=$(date +%s.%N)
if [ $pin = 1 ]; then
  # the services LocalNet runs and the images the release's compose names, by tag; each is pulled
  # once by tag and then recorded by the digest it resolved to
  files=(-f "$TREE/compose.yaml")
  [ -f "$TREE/resource-constraints.yaml" ] && files+=(-f "$TREE/resource-constraints.yaml")
  cfg=$(LOCALNET_DIR=$TREE IMAGE_TAG=$V PARTY_HINT=localnet-localparty-1 docker compose -p dfr-ln-pin \
    --project-directory "$TREE" --env-file "$TREE/compose.env" --env-file "$TREE/env/common.env" "${files[@]}" \
    --profile sv --profile app-provider --profile app-user config --format json 2>/dev/null)
  out=$HERE/$V/images.yaml
  {
    echo "# Splice LocalNet $V, every image pinned by its index digest: pulled by tag on $(date -u +%F)"
    echo "# by pull.sh --pin and recorded by the digest each tag resolved to. The tag stays in each"
    echo "# reference for readability; Docker resolves the digest. pull.sh pulls these references; the"
    echo "# runner starts LocalNet with --pull never."
    echo "services:"
  } >"$out"
  jq -r '.services | to_entries[] | "\(.key) \(.value.image)"' <<<"$cfg" | sort | while read -r svc img; do
    ref=${img%@*}
    t=$(date +%s.%N)
    # a host's own tag stays where it was: the pull by tag only finds the digest, and the tag goes back
    # before anything below can stop the script (a digest Docker names in another form, say)
    before=$(docker image inspect --format '{{.Id}}' "$ref" 2>/dev/null || true)
    docker pull -q "$img" >/dev/null
    after=$(docker image inspect --format '{{.Id}}' "$ref")
    if [ -n "$before" ] && [ "$before" != "$after" ]; then
      docker tag "$before" "$ref"
      echo "$ref pointed at $before on this host before the pull, and does again"
    fi
    repo=${ref%:*}
    d=$(docker image inspect --format '{{join .RepoDigests "\n"}}' "$after" | grep -F "$repo@" | head -n 1 || true)
    [ -n "$d" ] || { echo "no digest for $img" >&2; exit 1; }
    printf '  %s:\n    image: %s@%s\n' "$svc" "$ref" "${d#*@}" >>"$out"
    echo "pulled $img in $(secs "$t") s: ${d#*@}, $(docker image inspect --format '{{.Size}}' "$ref@${d#*@}") bytes"
  done
  echo "wrote $out"
else
  for img in $(sed -n 's/^ *image: *//p' "$HERE/$V/images.yaml" | sort -u); do
    case $img in *@sha256:*) ;; *) echo "not pinned by digest: $img" >&2; exit 1 ;; esac
    t=$(date +%s.%N)
    docker pull -q "$img" >/dev/null
    # the digest reference must resolve here, or the start fails with "No such image"
    echo "pulled $img in $(secs "$t") s, $(docker image inspect --format '{{.Size}}' "$img") bytes"
  done
fi
echo "images done in $(secs "$t0") s"
echo "end $(date -u +%FT%T.%3NZ)"
