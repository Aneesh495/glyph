#!/usr/bin/env bash
# Rebuild the actual compiler from a known locally generated source archive.
set -euo pipefail
root="$(cd "$(dirname "$0")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
git -C "$root" ls-files | grep -v "^\.github/" | LC_ALL=C sort > "$work/tracked.txt"
cmp "$work/tracked.txt" "$root/scripts/compiler-source-files.txt"
python3 "$root/scripts/package_compiler.py" "$work/a.tar.gz"
python3 "$root/scripts/package_compiler.py" "$work/b.tar.gz"
cmp "$work/a.tar.gz" "$work/b.tar.gz"
mkdir "$work/extracted"
tar -xzf "$work/a.tar.gz" -C "$work/extracted"
cd "$work/extracted/glyph"
python3 scripts/package_compiler.py "$work/c.tar.gz"
cmp "$work/a.tar.gz" "$work/c.tar.gz"
dune build @all
dune runtest
prefix="$work/installed"
dune install --prefix "$prefix" glyph
cd "$work"
fixture="$work/extracted/glyph/test/fixtures/guarded_nested_match.gl"
for level in 0 1 2; do
  test "$("$prefix/bin/glyph" run --opt-level "$level" "$fixture")" = 101
done
"$prefix/bin/glyph" coverage "$fixture" | grep -Fx 'match 1: domain=8 unconditionally_uncovered=0'
python3 "$work/extracted/glyph/scripts/verify_integer_partitions.py" "$prefix/bin/glyph"
mkdir -p "$root/dist"
cp "$work/a.tar.gz" "$root/dist/glyph-compiler-source.tar.gz"
echo 'Full compiler source archive reproduced; relocated tests and installed acceptance passed.'
