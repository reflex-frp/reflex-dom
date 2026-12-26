#!/usr/bin/env bash
# Run the reflex-dom-core hydration test suite.
#
# nix-shell's TMPDIR is too long for Chrome's Unix socket path, see
# Test.Util.ChromeFlags.
set -euo pipefail
cd "$(dirname "$0")"

nix-shell \
  -p selenium-server-standalone chromium chromedriver jre which fontconfig \
  --run 'export TMPDIR=/tmp; cabal test hydration'
