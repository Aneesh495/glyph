#!/usr/bin/env python3
"""Independent replay of typed integer coverage through the installed Glyph compiler."""
from pathlib import Path
from itertools import product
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


def field_cases():
    """Independent literal representatives; no compiler coverage implementation imported."""
    tuple_rows = [(lambda v: v == (0, 10), 1, False),
                  (lambda v: v[0] == 1, 2, False),
                  (lambda v: v[1] == 20, 3, True)]
    variant_rows = [(lambda v: v == ("Alpha", 0), 1, False),
                    (lambda v: v == ("Beta", 10), 2, False),
                    (lambda v: v[0] == "Alpha", 3, True)]
    wide_rows = [(lambda v: v == (0, 1, 2, 3, 4), 1, False),
                 (lambda v: True, 0, False)]

    def tuples(values):
        return [(v, "(" + ", ".join(map(str, v)) + ")", "(" + ", ".join(map(str, v)) + ")")
                for v in values]

    return [
        ("tuple", "Independent tuple fields",
         "let f x = match x with | (0, 10) -> 1 | (1, _) -> 2 | (_, 20) when false -> 3\n",
         tuples(product((0, 1, 2), (10, 20, 0))), tuple_rows),
        ("variant", "Constructor-local integer literals",
         "type Choice = Alpha Int | Beta Int\nlet f x = match x with | Alpha 0 -> 1 | Beta 10 -> 2 | Alpha _ when false -> 3\n",
         [(("Alpha", 0), "(Alpha 0)", "Alpha(0)"), (("Alpha", 1), "(Alpha 1)", "Alpha(1)"),
          (("Beta", 10), "(Beta 10)", "Beta(10)"), (("Beta", 0), "(Beta 0)", "Beta(0)")], variant_rows),
        ("wide", "Five independent integer fields",
         "let f x = match x with | (0, 1, 2, 3, 4) -> 1 | _ -> 0\n",
         tuples(product((0, 1), (1, 0), (2, 0), (3, 0), (4, 0))), wide_rows),
    ]


def capture_field_cases(exe, source):
    """Exercise all representatives at each optimization level in a real installed CLI."""
    receipts = []
    for key, title, definition, representatives, rows in field_cases():
        total = len(representatives)
        remaining = set(range(total))
        counts = []
        expected = [None] * total
        for matches, output, guarded in rows:
            new = {i for i in remaining if matches(representatives[i][0])}
            counts.append({"possible": len(new), "guarded": guarded})
            if not guarded:
                for i in new:
                    expected[i] = output
                remaining -= new

        source.write_text(definition)
        report = invoke(exe, ["coverage", "--integer-partitions", "--budget", str(total)], source)
        header = f"match 1: integer_partition_cells={total} unconditionally_uncovered_cells={len(remaining)}"
        require(report.returncode == 0 and report.stdout.splitlines()[0] == header,
                f"{key}: wrong field-local cells", report)
        lines = report.stdout.splitlines()[1:]
        witness = None
        if remaining:
            valid_witnesses = {representatives[i][2] for i in remaining}
            require(lines and lines[0].startswith("  missing representative: "),
                    f"{key}: no concrete witness", report)
            witness = lines.pop(0).removeprefix("  missing representative: ")
            require(witness in valid_witnesses, f"{key}: witness is actually covered", report)
        expected_lines = [
            f"  arm {i + 1}: possible_new_cells={row['possible']} guarded={str(row['guarded']).lower()}"
            for i, row in enumerate(counts)
        ]
        require(lines == expected_lines, f"{key}: field-local arm counts disagree", report)

        budget = invoke(exe, ["coverage", "--integer-partitions", "--budget", str(total - 1)], source)
        require(budget.returncode == 0 and budget.stdout.startswith("match 1: unknown ("),
                f"{key}: budget must abstain below exact size", budget)
        default = invoke(exe, ["coverage"], source)
        require(default.returncode == 0 and default.stdout.startswith("match 1: unknown ("),
                f"{key}: default finite-only coverage must abstain", default)

        values = []
        for i, (_, argument, display) in enumerate(representatives):
            source.write_text(definition + f"let main = print_int (f {argument})\n")
            levels = []
            for level in (0, 1, 2):
                execution = invoke(exe, ["run", "--opt-level", str(level)], source)
                if expected[i] is None:
                    require(execution.returncode > 0 and "match failure" in execution.stderr
                            and execution.stdout.strip() == "", f"{key}: missing cell ran at O{level}", execution)
                    levels.append({"level": level, "status": "match failure", "output": ""})
                else:
                    require(execution.returncode == 0 and execution.stdout.strip() == str(expected[i]),
                            f"{key}: representative {display} at O{level}", execution)
                    levels.append({"level": level, "status": "matched", "output": execution.stdout.strip()})
            values.append({"representative": display, "uncovered": expected[i] is None, "levels": levels})
        receipts.append({"key": key, "title": title, "source": definition, "cells": total,
                         "uncovered": len(remaining), "witness": witness, "rows": counts,
                         "report": report.stdout, "budget_report": budget.stdout, "default_report": default.stdout,
                         "representatives": values})
    return receipts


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
        receipts = capture_field_cases(exe, source)
        cells = sum(case["cells"] for case in receipts)
        failed = sum(case["uncovered"] for case in receipts) * 3
        require(cells == 45 and failed == 21, "independent field oracle fixture count changed")
        print(f"Independent installed replay: {coverage_checks} exact coverage reports; "
              f"{execution_checks} actual representative executions; 3 uncovered witness failures.")
        print(f"Field-local installed replay: {len(receipts)} exact field reports; {cells} representatives; "
              f"{cells * 3} executions; {failed} uncovered runtime failures; 6 conservative abstentions.")


if __name__ == "__main__":
    main()
