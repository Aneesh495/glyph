#!/usr/bin/env bash
set -euo pipefail
root="$(cd "$(dirname "$0")/../.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
cd "$root"
dune build study/coverage/coverage_cli.exe
cp _build/default/study/coverage/coverage_cli.exe "$work/coverage-study"
cd "$work"
fixture="$root/study/coverage/fixtures/example.gci"
./coverage-study ANALYZE 10000 < "$fixture" > report
grep -F 'complete uncovered=0 ' report
grep -F 'row=0 owned=3 witness=0,0 ' report
grep -F 'row=1 owned=3 witness=1,0 ' report
./coverage-study PROVE 10000 < "$fixture" > proof.hex
./coverage-study PROVE 10000 < "$fixture" > repeat.hex
cmp proof.hex repeat.hex
cmp proof.hex "$root/study/coverage/fixtures/example.gcp1.hex"
./coverage-study REPLAY 100000 < proof.hex | grep -F 'verified work='
./coverage-study COMPACT 100000 < proof.hex > compact.hex
./coverage-study REPLAY 100000 < compact.hex | grep -F 'verified work='
./coverage-study COMPACT 100000 < compact.hex > compact-repeat.hex
cmp compact.hex compact-repeat.hex
set +e
./coverage-study PROVE 0 < "$fixture" > unknown.hex
unknown=$?
printf '47435031' | ./coverage-study REPLAY 100000 > invalid
invalid=$?
./coverage-study REPLAY 0 < proof.hex > inconclusive
inconclusive=$?
set -e
test "$unknown" = 3 && test ! -s unknown.hex
test "$invalid" = 2 && test ! -s invalid
test "$inconclusive" = 3 && test ! -s inconclusive
echo "verified relocated native categorical coverage commands, proof and compaction replay, unknown and invalid"
