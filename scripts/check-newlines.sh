#!/usr/bin/env bash
# purs-tidy neither adds a final newline nor objects to a missing one: it
# preserves whatever it is handed, and `purs-tidy check` passes either way. So
# nothing else in the toolchain notices a file that ends mid-line — which is
# how a truncated module gets committed looking well-formed. This notices.
set -euo pipefail

missing=()
while IFS= read -r file; do
  # Command substitution strips trailing newlines, so `tail -c1` comes back
  # empty exactly when the last byte is one. Anything else means it is not.
  if [ -n "$(tail -c1 "$file")" ]; then
    missing+=("$file")
  fi
done < <(find src test -name '*.purs' | sort)

if [ ${#missing[@]} -gt 0 ]; then
  echo "no newline at end of file:" >&2
  printf '  %s\n' "${missing[@]}" >&2
  exit 1
fi

echo "all .purs files under src and test end with a newline"
