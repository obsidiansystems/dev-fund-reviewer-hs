#!/usr/bin/env bash
# Build dfreview-run and dfreview-proxy from flake.nix inside a pinned nixos/nix
# container and load them into the host's Docker. The host needs Docker, not Nix.
#
#   sandbox/nix/build.sh [--lock] [--out images.json] [runImage|proxyImage ...]
#
# --lock writes flake.lock for the nixpkgs revision flake.nix names (run once, then commit it).
# --out writes the image IDs into the given images.json.
set -euo pipefail

NIX_IMAGE=${NIX_IMAGE:-nixos/nix:2.35.4@sha256:f159a58f390677f41e8e900a74b6e2f9c7f27b364122ae6acf7a652ce6c551c0}
# the store volume is named after the Nix version: a volume filled by an older image lacks the newer nix
NIX_VOLUME=${NIX_VOLUME:-dfr-sbx-nix-2.35.4}
SLICE=${DFREVIEW_CGROUP_PARENT:-dfreview.slice}
SRC=$(cd "$(dirname "$0")" && pwd)

lock=0
out=
targets=()
while [ $# -gt 0 ]; do
  case $1 in
    --lock) lock=1 ;;
    --out) out=$2; shift ;;
    runImage|proxyImage) targets+=("$1") ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
  shift
done
[ ${#targets[@]} -gt 0 ] || targets=(proxyImage runImage)

docker volume inspect "$NIX_VOLUME" >/dev/null 2>&1 || docker volume create --label dfreview.owner=dfr-sbx "$NIX_VOLUME" >/dev/null

nix_run() {
  # trusted infrastructure: it builds pinned nixpkgs expressions and DA's SDK, never a team's code
  docker run --rm --name "dfr-sbx-nix-$$-$RANDOM" --cgroup-parent="$SLICE" \
    -v "$NIX_VOLUME":/nix -v "$SRC":/src"$1" -w /src \
    -e NIX_CONFIG=$'experimental-features = nix-command flakes\nmax-jobs = auto\naccept-flake-config = false' \
    "$NIX_IMAGE" sh -c "$2"
}

if [ $lock = 1 ]; then
  nix_run '' "nix flake lock path:/src"
fi
[ -f "$SRC/flake.lock" ] || { echo "flake.lock is missing; run with --lock first" >&2; exit 1; }

declare -A ids
for t in "${targets[@]}"; do
  start=$(date +%s)
  # the stream script reads store paths, so it runs in the same container as the build;
  # Nix's progress goes to stderr and only the image tarball to stdout
  loaded=$(nix_run ':ro' "nix build --no-link --no-write-lock-file --print-out-paths path:/src#$t > /tmp/out && exec \"\$(cat /tmp/out)\"" | docker image load)
  echo "$loaded" >&2
  ref=$(echo "$loaded" | sed -n 's/^Loaded image: //p' | tail -n 1)
  id=$(docker image inspect --format '{{.Id}}' "$ref")
  size=$(docker image inspect --format '{{.Size}}' "$ref")
  echo "$t: $ref $id $size bytes, $(( $(date +%s) - start )) s" >&2
  ids[$t]="$ref $id $size"
done

if [ -n "$out" ]; then
  [ -f "$out" ] || echo '{}' > "$out"
  tmp=$(mktemp)
  cp "$out" "$tmp"
  for t in "${!ids[@]}"; do
    read -r ref id size <<<"${ids[$t]}"
    key=$([ "$t" = runImage ] && echo run || echo proxy)
    jq --arg k "$key" --arg ref "$ref" --arg id "$id" --argjson size "$size" \
      '.[$k] = ((.[$k] // {}) + {tag: $ref, id: $id, bytes: $size})' "$tmp" > "$tmp.new" && mv "$tmp.new" "$tmp"
  done
  rev=$(jq -r '.nodes.nixpkgs.locked.rev' "$SRC/flake.lock")
  jq --arg rev "$rev" --arg nix "$NIX_IMAGE" '.builtWith = {nixImage: $nix, nixpkgs: $rev}' "$tmp" > "$out"
  rm -f "$tmp"
  echo "wrote $out" >&2
fi
