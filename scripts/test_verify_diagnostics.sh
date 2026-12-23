#!/usr/bin/env bash
set -euo pipefail
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
scratch="$(mktemp -d "${TMPDIR:-/tmp}/glyph-diagnostic-test.XXXXXX")"
trap 'rm -rf "$scratch"' EXIT
mkdir -p "$scratch"/{bin,scripts,_build/default/bin,examples,test/fixtures}
cp "$root/scripts/verify.sh" "$scratch/scripts/"
cp "$root"/examples/{fib,ackermann,list_map}.gl "$scratch/examples/"
cp "$root"/test/fixtures/{type_error,match_fail}.gl "$scratch/test/fixtures/"
printf '#!/bin/sh\nexit 0\n' > "$scratch/bin/dune"
cat > "$scratch/_build/default/bin/glyph_cli.exe" <<'STUB'
#!/usr/bin/env bash
case "$1:$2" in
  typecheck:test/fixtures/type_error.gl|compile:test/fixtures/type_error.gl)
    if [[ "$FAKE_DIAGNOSTICS" != unrelated ]]; then echo '[E0001] error: type mismatch' >&2
    else echo 'unrelated file read failure' >&2; fi
    exit 1;;
  run:test/fixtures/match_fail.gl)
    if [[ "$FAKE_DIAGNOSTICS" != unrelated ]]; then echo 'Runtime error: abort: match failure' >&2
    else echo 'unrelated file read failure' >&2; fi
    exit 1;;
  run:examples/fib.gl)
    if [[ "$FAKE_DIAGNOSTICS" = split_output ]]; then
      printf '5\n5\n'
      exit 0
    fi
    if [[ "$FAKE_DIAGNOSTICS" = crlf ]]; then
      printf '55\r\n'
      exit 0
    fi
    echo 55
    if [[ "$FAKE_DIAGNOSTICS" = example_fail ]]; then
      echo 'intentional execution failure' >&2
      exit 9
    fi
    exit 0;;
  run:examples/ackermann.gl) echo 61;;
  run:examples/list_map.gl) echo 30;;
  run:*) echo 55;;
  compile:*) printf 'fixture\n' > "$4";;
esac
STUB
chmod +x "$scratch/bin/dune" "$scratch/_build/default/bin/glyph_cli.exe"
run() {
  PATH="$scratch/bin:/usr/bin:/bin" FAKE_DIAGNOSTICS="$1" bash "$scratch/scripts/verify.sh"
}
if run unrelated > "$scratch/bad" 2>&1; then
  cat "$scratch/bad" >&2
  echo 'Verifier accepted unrelated errors as compiler diagnostics' >&2
  exit 1
fi
grep -q 'unrelated file read failure' "$scratch/bad"
grep -q '3 GATES FAILED' "$scratch/bad"
run exact > "$scratch/good"
grep -q 'ALL VERIFICATION GATES PASSED' "$scratch/good"
printf 'Positive and negative diagnostic controls passed.\n'

if run example_fail > "$scratch/example_fail" 2>&1; then
  cat "$scratch/example_fail" >&2
  echo 'Verifier passed an example process that exited unsuccessfully' >&2
  exit 1
fi
grep -q 'intentional execution failure' "$scratch/example_fail"
grep -Eq 'Gate 3 +: \[FAIL\]' "$scratch/example_fail"
grep -Eq 'Gate 4 +: \[PASS\]' "$scratch/example_fail"
grep -q '1 GATES FAILED' "$scratch/example_fail"

if run split_output > "$scratch/split_output" 2>&1; then
  cat "$scratch/split_output" >&2
  echo 'Verifier accepted two separate outputs as one canonical value' >&2
  exit 1
fi
grep -Eq 'Gate 3 +: \[FAIL\]' "$scratch/split_output"
grep -Eq 'Gate 4 +: \[PASS\]' "$scratch/split_output"
grep -q '1 GATES FAILED' "$scratch/split_output"

run crlf > "$scratch/crlf"
grep -q 'ALL VERIFICATION GATES PASSED' "$scratch/crlf"
