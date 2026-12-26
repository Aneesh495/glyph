#!/usr/bin/env bash
set -euo pipefail
root="$(cd "$(dirname "$0")/../.." && pwd)"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
mkdir -p "$root/dist" "$tmp/extracted"
archive="$root/dist/glyph-coverage-study-source.tar.gz"
python3 "$root/study/coverage/package.py" "$archive"
python3 - "$archive" <<'PY'
import hashlib, json, sys, tarfile
with tarfile.open(sys.argv[1], "r:gz") as t:
    manifest = json.load(t.extractfile("study/coverage/source-manifest.json"))
    assert len(manifest["inputs"]) == 13
    assert len(manifest["members"]) == 14
    assert sorted(t.getnames()) == sorted(
        [row["path"] for row in manifest["members"]] +
        ["study/coverage/source-manifest.json"])
    for row in manifest["members"]:
        data = t.extractfile(row["path"]).read()
        assert len(data) == row["bytes"]
        assert hashlib.sha256(data).hexdigest() == row["sha256"]
    assert t.extractfile("dune-project").read() == t.extractfile("study/coverage/package-project").read()
PY
tar -xzf "$archive" -C "$tmp/extracted"
(
    cd "$tmp/extracted"
    dune build @all
    dune runtest --force
    bash study/coverage/verify-cli.sh
    python3 study/coverage/package.py "$tmp/repacked.tar.gz"
)
cmp "$archive" "$tmp/repacked.tar.gz"
echo "verified 13-input standalone source package and identical relocated repack"
