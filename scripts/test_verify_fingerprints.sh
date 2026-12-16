#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
scratch="$(mktemp -d "${TMPDIR:-/tmp}/glyph_checksum_test.XXXXXX")"
trap 'rm -rf -- "$scratch"' EXIT
mkdir -p "$scratch/bin"

cat > "$scratch/bin/sha256sum" <<'SH'
#!/bin/sh
echo 'intentional checksum failure' >&2
exit 73
SH
chmod +x "$scratch/bin/sha256sum"

if PATH="$scratch/bin:$PATH" bash "$ROOT_DIR/scripts/verify.sh" > "$scratch/output" 2>&1; then
  cat "$scratch/output" >&2
  echo 'Verifier succeeded after checksum failure' >&2
  exit 1
fi
grep -q 'intentional checksum failure' "$scratch/output"
if grep -q 'ALL VERIFICATION GATES PASSED' "$scratch/output"; then
  cat "$scratch/output" >&2
  exit 1
fi
