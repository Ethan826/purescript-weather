#!/usr/bin/env bash
# Bundles through zephyr, which tree-shakes CoreFn before esbuild sees the JS.
#
# STATUS: zephyr 0.5.2 (the last release, from 2022) miscompiles this
# dependency set — it drops the specialised dictionary binding
#   var alt = Control_Alt.alt(Parsing.altParserT)
# from Parsing.Combinators while leaving its 20 call sites in place, so the
# bundle dies at load with "ReferenceError: alt is not defined". The check at
# the end of this script catches that. It bought 0.6% over plain `spago bundle`
# when it did run, so `npm run bundle` is the one to use.
set -euo pipefail

ZEPHYR_VERSION=v0.5.2
BIN_DIR=bin
OUT=dist/weather-dce.js
ROOT=$(pwd)

case "$(uname -s)" in
  Darwin) ASSET=macOS.tar.gz; SHA1=503a449bd550adc6db842504a62c82f267b6d9e0 ;;
  Linux) ASSET=Linux.tar.gz; SHA1=0d3d1e581b3101b9cff243c6dde5b393b6181c32 ;;
  *) echo "no zephyr build for $(uname -s)" >&2; exit 1 ;;
esac

# The published binaries are x86_64 only; an arm64 Mac runs this under Rosetta.
if [ ! -x "$BIN_DIR/zephyr" ]; then
  echo "fetching zephyr $ZEPHYR_VERSION"
  mkdir -p "$BIN_DIR"
  curl -sSL -o "$BIN_DIR/$ASSET" \
    "https://github.com/coot/zephyr/releases/download/$ZEPHYR_VERSION/$ASSET"
  echo "$SHA1  $BIN_DIR/$ASSET" | shasum -a 1 -c -
  tar xzf "$BIN_DIR/$ASSET" -C "$BIN_DIR" --strip-components=1 zephyr/zephyr
  rm "$BIN_DIR/$ASSET"
  chmod +x "$BIN_DIR/zephyr"
fi

# spago already emits corefn and sourcemaps alongside the js, which is
# everything zephyr reads — it refuses a --codegen of our own.
spago build
"$BIN_DIR/zephyr" -g js,sourcemaps Main.main

mkdir -p dist
npx --no-install esbuild dce-output/Main/index.js \
  --bundle --platform=node --minify --sourcemap --outfile="$OUT"

# zephyr can leave a binding it removed still referenced, and that only shows
# up once the module graph is evaluated. Running the bundle from an empty
# directory evaluates all of it and then stops at the app's own missing-key
# error, before any network call.
CHECK_DIR=$(mktemp -d)
CHECK_LOG=$CHECK_DIR/run.log
(cd "$CHECK_DIR" && env -u OPEN_WEATHER_API_KEY node "$ROOT/$OUT") > "$CHECK_LOG" 2>&1 || true

if ! grep -qa "OPEN_WEATHER_API_KEY must be set" "$CHECK_LOG"; then
  echo "zephyr produced a bundle that does not evaluate; $OUT is not usable" >&2
  grep -m1 -aoE "^[A-Za-z]*Error: .{0,60}" "$CHECK_LOG" >&2 || true
  rm -rf "$CHECK_DIR" "$OUT" "$OUT.map"
  exit 1
fi
rm -rf "$CHECK_DIR"

echo "wrote $OUT"
