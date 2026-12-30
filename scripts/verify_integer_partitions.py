#!/usr/bin/env python3
"""Independent replay of typed integer coverage through the installed Glyph compiler."""
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory


def invoke(executable, args, path):
    return subprocess.run(
        [str(executable), *args, str(path)], capture_output=True,
        text=True, timeout=20, check=False,
    )


def require(condition, message, process=None):
    if not condition:
        detail = "" if process is None else (
            f"\nexit={process.returncode}\nstdout={process.stdout}\nstderr={process.stderr}"
        )
        raise AssertionError(message + detail)


def pattern(mask):
    return " | ".join(str(i) for i in range(3) if mask & (1 << i))


def guard(flag):
    return " when false" if flag else ""


def main():
    if len(sys.argv) != 2:
        raise SystemExit("usage: verify_integer_partitions.py INSTALLED_GLYPH")
    exe = Path(sys.argv[1]).resolve()
    cases = [(1, 6), (3, 5), (7, 1), (2, 5), (4, 3), (5, 6)]
    coverage_checks = 0
    execution_checks = 0
    with TemporaryDirectory(prefix="glyph-integer-partitions-") as directory:
        source = Path(directory) / "fixture.gl"
        for a, b in cases:
            for ga in (False, True):
                for gb in (False, True):
                    definition = (
                        f"let f x = match x with | {pattern(a)}{guard(ga)} -> 10 "
                        f"| {pattern(b)}{guard(gb)} -> 20 | _ -> 30\n"
                    )
                    require(a | b == 7, "oracle must include all three tested literals")
                    remaining1 = 15 & ~(0 if ga else a)
                    remaining2 = remaining1 & ~(0 if gb else b)
                    expected_coverage = (
                        "match 1: integer_partition_cells=4 unconditionally_uncovered_cells=0\n"
                        f"  arm 1: possible_new_cells={a.bit_count()} guarded={str(ga).lower()}\n"
                        f"  arm 2: possible_new_cells={(b & remaining1).bit_count()} guarded={str(gb).lower()}\n"
                        f"  arm 3: possible_new_cells={remaining2.bit_count()} guarded=false\n"
                    )
                    source.write_text(definition)
                    result = invoke(exe, ["coverage", "--integer-partitions"], source)
                    require(result.returncode == 0 and result.stdout == expected_coverage,
                            "coverage cells disagree with independent literal masks", result)
                    coverage_checks += 1
                    for representative in range(4):
                        bit = 1 << representative
                        expected = 10 if not ga and a & bit else (
                            20 if not gb and b & bit else 30
                        )
                        source.write_text(definition + f"let main = print_int (f {representative})\n")
                        for level in (0, 1, 2):
                            execution = invoke(exe, ["run", "--opt-level", str(level)], source)
                            require(execution.returncode == 0 and execution.stdout.strip() == str(expected),
                                    f"representative {representative} disagrees at O{level}", execution)
                            execution_checks += 1
        incomplete = "let f x = match x with | 0 -> 1\nlet main = print_int (f 1)\n"
        source.write_text(incomplete)
        report = invoke(exe, ["coverage", "--integer-partitions"], source)
        require(report.returncode == 0 and "missing representative: 1" in report.stdout,
                "missing concrete representative was not reported", report)
        for level in (0, 1, 2):
            execution = invoke(exe, ["run", "--opt-level", str(level)], source)
            require(execution.returncode > 0 and "match failure" in execution.stderr,
                    "reported uncovered integer did not reproduce match failure", execution)
        print(f"Independent installed replay: {coverage_checks} exact coverage reports; "
              f"{execution_checks} actual representative executions; 3 uncovered witness failures.")


if __name__ == "__main__":
    main()
