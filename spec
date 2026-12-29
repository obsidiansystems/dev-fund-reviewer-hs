#!/usr/bin/env bash
# Run one spec module without building the project.
#
#   ./spec Dfreview.FooSpec
set -euo pipefail
cd "$(dirname "$0")"
run="ghc -no-keep-hi-files -no-keep-o-files -hide-package base64-bytestring -hide-package cryptohash -hide-package cryptonite -hide-package crypto-api -hide-package memory -XGHC2024 -XOverloadedStrings -isrc -iwriter/src -itest -e 'Test.Hspec.hspec $1.spec' test/$(echo "$1" | tr . /).hs"
if command -v ghc >/dev/null && ghc-pkg list hspec 2>/dev/null | grep -q hspec; then eval "$run"; else nix develop -c bash -c "$run"; fi
