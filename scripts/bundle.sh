#!/usr/bin/env bash
# `spago bundle`, plus the two things it cannot do itself: put the
# --enable-source-maps flag on the shebang, and mark the result executable.
# Every step is checked, so a bundle that reaches the end is one that runs and
# whose stack traces resolve to .purs.
set -euo pipefail

OUT=dist/weather.js
SHEBANG='#!/usr/bin/env -S node --enable-source-maps'
ROOT=$(pwd)

# spago shells out to esbuild by name, so make the project's copy findable
# whether this runs through `npm run bundle` or on its own.
PATH="$ROOT/node_modules/.bin:$PATH"

spago bundle

# Source maps have to be switched on before the module loads, so the bundle
# cannot switch them on for itself — `process.setSourceMapsEnabled(true)` in
# the bundle is too late to register its own map. The flag has to come from
# the command line, which for a self-executing file means the shebang.
# Spago writes a plain `#!/usr/bin/env node`; replacing that one line keeps the
# line count, and so keeps the source map aligned.
if ! head -1 "$OUT" | grep -q '^#!'; then
  echo "expected a shebang on line 1 of $OUT, spago wrote: $(head -1 "$OUT")" >&2
  exit 1
fi
printf '%s\n' "$SHEBANG" > "$OUT.tmp"
tail -n +2 "$OUT" >> "$OUT.tmp"
mv "$OUT.tmp" "$OUT"
chmod +x "$OUT"

# Running from an empty directory reaches the app's own missing-key error
# without a network call, and the frames prove the map is being applied.
CHECK_DIR=$(mktemp -d)
CHECK_LOG=$CHECK_DIR/run.log
(cd "$CHECK_DIR" && env -u OPEN_WEATHER_API_KEY "$ROOT/$OUT") > "$CHECK_LOG" 2>&1 || true

fail() {
  echo "$1" >&2
  head -20 "$CHECK_LOG" | cut -c1-200 >&2
  rm -rf "$CHECK_DIR"
  exit 1
}

grep -qa "OPEN_WEATHER_API_KEY must be set" "$CHECK_LOG" ||
  fail "$OUT did not run to its own error"
grep -qa "\.purs:[0-9]" "$CHECK_LOG" ||
  fail "$OUT ran but its stack trace was not mapped back to .purs"
rm -rf "$CHECK_DIR"

echo "wrote $OUT ($(wc -c < "$OUT" | tr -d ' ') bytes), shebang and source maps verified"
