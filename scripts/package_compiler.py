#!/usr/bin/env python3
"""Reproducible source archive for the full local Glyph compiler."""
import argparse
import gzip
import hashlib
import io
from pathlib import Path, PurePosixPath
import tarfile

ROOT = Path(__file__).resolve().parents[1]
MANIFEST = "scripts/compiler-source-files.txt"


def sources():
    entries = (ROOT / MANIFEST).read_text(encoding="utf-8").splitlines()
    if entries != sorted(set(entries)) or MANIFEST not in entries:
        raise ValueError("source manifest must be sorted, unique and self-contained")
    for name in entries:
        path = PurePosixPath(name)
        if path.is_absolute() or ".." in path.parts or name != str(path):
            raise ValueError("invalid manifest path")
        source = ROOT / name
        if not source.is_file() or source.is_symlink():
            raise ValueError("missing or nonregular source: " + name)
        yield name, source.read_bytes()


def archive(output):
    with output.open("wb") as raw:
        with gzip.GzipFile(filename="", fileobj=raw, mode="wb", mtime=0) as compressed:
            with tarfile.open(fileobj=compressed, mode="w", format=tarfile.USTAR_FORMAT) as tar:
                for name, data in sources():
                    info = tarfile.TarInfo("glyph/" + name)
                    info.size = len(data)
                    info.mode = 0o755 if name == "scripts/verify.sh" else 0o644
                    info.uid = info.gid = info.mtime = 0
                    info.uname = info.gname = ""
                    tar.addfile(info, io.BytesIO(data))
    return hashlib.sha256(output.read_bytes()).hexdigest()


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("output", type=Path)
    args = p.parse_args()
    print(archive(args.output))
