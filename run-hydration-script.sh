#!/usr/bin/env bash
# Run the reflex-dom-core hydration test suite.
#
# TMPDIR is forced to /tmp because Chrome places its singleton socket under
# $TMPDIR, and nix-shell's default TMPDIR is long enough to exceed the
# 108-character AF_UNIX socket path limit, which makes Chrome abort at
# startup (see Test.Util.ChromeFlags for the in-process counterpart).
set -euo pipefail
cd "$(dirname "$0")"

nix-shell \
  -p selenium-server-standalone chromium chromedriver jre which fontconfig \
  --run 'export TMPDIR=/tmp; cabal test hydration'
