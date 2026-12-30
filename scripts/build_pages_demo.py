"""Capture reviewed Glyph examples through the installed native compiler."""

import hashlib
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[1]
PROGRAMS = (
    ("fib", "Fibonacci", "examples/fib.gl", "55"),
    ("ack", "Ackermann (small fixture)", "examples/ackermann.gl", "61"),
    ("list", "List map and fold", "examples/list_map.gl", "30"),
    ("guard", "Nested guarded matching", "test/fixtures/guarded_nested_match.gl", "101"),
)
BAD = "test/fixtures/type_error.gl"
PINS = {
    "examples/fib.gl": "a74dc72bf015fd97f4fbb70e84b769bfa4df6f383b8b1f79fb061ee7cd001dc7",
    "examples/list_map.gl": "6fc82e58e01cdb9dbb63bedbca7b1530af6362a1d617686eeba5efa81e372e63",
    "examples/ackermann.gl": "070bd5ac8bfa9bbf646284775d19196cc7b65e512b3ce485222752a3da1d768e",
    "test/fixtures/guarded_nested_match.gl": "e340ac2afa22d29a5411e54348d8001502fa952608d15ce4e30fa1b322505882",
    BAD: "39a3e0a3238e414e0b9aacb51f9a5a9b0dfc1ea726fecfdb1eb1f1601245e3e8",
}


def sha(data):
    return hashlib.sha256(data).hexdigest()


def reviewed_sources(root=ROOT):
    result = {}
    for path, expected in PINS.items():
        data = (root / path).read_bytes()
        if sha(data) != expected:
            raise ValueError("Reviewed public source changed: " + path)
        result[path] = data.decode("utf-8")
    return result


def build(binary, out):
    from verify_integer_partitions import capture_field_cases

    sources = reviewed_sources()

    def run(*args, reject=False):
        completed = subprocess.run([str(binary), *args], cwd=ROOT, capture_output=True,
                                   text=True, timeout=30)
        if reject:
            assert completed.returncode != 0 and completed.stdout.strip() == ""
            assert completed.stderr.strip()
            return completed.stderr
        if completed.returncode != 0:
            raise RuntimeError("Native Glyph command failed: " + args[0])
        return completed.stdout

    cases = []
    with tempfile.TemporaryDirectory() as temp:
        for key, name, path, expected in PROGRAMS:
            parsed = run("parse", path)
            types = run("typecheck", path)
            assert "typecheck ok" in types
            coverage = run("coverage", path)
            if key == "guard":
                assert "match 1: domain=8 unconditionally_uncovered=0" in coverage
            levels = []
            for level in (0, 1, 2):
                output = Path(temp) / f"{key}-{level}.gbc"
                run("compile", "--opt", "--opt-level", str(level), "-o", str(output), path)
                data = output.read_bytes()
                disassembly = run("disasm", str(output))
                native = run("run", str(output)).strip()
                assert native == expected and disassembly.strip()
                levels.append({"level": level, "bytecode_bytes": len(data),
                               "bytecode_sha256": sha(data), "disassembly": disassembly,
                               "output": native})
            cases.append({"key": key, "name": name, "source": sources[path], "source_sha256": PINS[path],
                          "ast": parsed, "typecheck": types, "coverage": coverage, "levels": levels})
        field_cases = capture_field_cases(binary, Path(temp) / "integer-fields.gl")
        assert sum(case["cells"] for case in field_cases) == 45
    bad = run("typecheck", BAD, reject=True)
    assert reviewed_sources() == sources
    source = subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=ROOT, text=True).strip()
    out.mkdir(parents=True, exist_ok=True)
    for name in ("index.html", "style.css", "app.js"):
        shutil.copyfile(ROOT / "pages-demo" / name, out / name)
    (out / "capture.json").write_text(json.dumps(
        {"source_commit": source, "compiler_version": run("--version").strip(),
         "programs": cases, "integer_coverage": field_cases, "negative": {"source": sources[BAD], "diagnostic": bad}}, indent=2
    ) + "\n")


if __name__ == "__main__":
    build(Path(sys.argv[1]).resolve(), Path(sys.argv[2]).resolve())
