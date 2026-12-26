#!/usr/bin/env python3
"""Deterministic standalone finite categorical study source package."""
import gzip
import hashlib
import io
import json
from pathlib import Path
import sys
import tarfile

ROOT = Path(__file__).resolve().parents[2]
FILES = sorted([
    "LICENSE",
    "study/coverage/README.md",
    "study/coverage/dune",
    "study/coverage/finite_coverage.ml",
    "study/coverage/finite_coverage.mli",
    "study/coverage/test_finite_coverage.ml",
    "study/coverage/coverage_cli.ml",
    "study/coverage/fixtures/example.gci",
    "study/coverage/fixtures/example.gcp1.hex",
    "study/coverage/verify-cli.sh",
    "study/coverage/package-project",
    "study/coverage/package.py",
    "study/coverage/verify-package.sh",
])

def package(target):
    sources = {path: (ROOT / path).read_bytes() for path in FILES}
    members = dict(sources)
    members["dune-project"] = sources["study/coverage/package-project"]
    manifest = {
        "version": 1,
        "inputs": FILES,
        "members": [
            {"path": p, "bytes": len(data),
             "sha256": hashlib.sha256(data).hexdigest()}
            for p, data in sorted(members.items())
        ],
    }
    members["study/coverage/source-manifest.json"] = (
        json.dumps(manifest, sort_keys=True, separators=(",", ":")) + "\n"
    ).encode()
    output = io.BytesIO()
    with gzip.GzipFile(filename="", fileobj=output, mode="wb", mtime=0) as zipped:
        with tarfile.open(fileobj=zipped, mode="w", format=tarfile.USTAR_FORMAT) as archive:
            for path, value in sorted(members.items()):
                info = tarfile.TarInfo(path)
                info.size = len(value)
                info.mtime = 0
                info.mode = 0o644
                info.uid = info.gid = 0
                info.uname = info.gname = ""
                archive.addfile(info, io.BytesIO(value))
    data = output.getvalue()
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_bytes(data)
    print(f"coverage source archive bytes={len(data)} sha256={hashlib.sha256(data).hexdigest()}")

if __name__ == "__main__":
    if len(sys.argv) != 2:
        raise SystemExit("usage: package.py output.tar.gz")
    package(Path(sys.argv[1]))
