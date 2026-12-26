# Finite categorical coverage study

This standalone OCaml mathematical workbench is not linked to the Glyph
compiler, evaluator or VM. It represents finite categorical products as
Cartesian boxes whose coordinate masks describe allowed abstract symbols.

Subtracting a box splits its remainder into disjoint pieces indexed by the
first coordinate outside the intersection. Iteratively removing matched
pieces gives each ordered pattern exactly its first-match ownership, including
zero-volume redundant patterns and explicit uncovered points. Counts and
lexicographically first witnesses are exact. Budget exhaustion returns
unknown and no partial report. Universes have up to eight dimensions of up to
eight symbols; the symbolic partition cap is explicit.

`dune runtest study/coverage` enumerates 32,768 ordered three-row matrices and
196,608 direct tuples on a 2×3 product. It independently checks ownership,
witnesses, disjointness and residual coverage, including exact work cutoffs.
This is a finite mathematical model, not a full language exhaustiveness claim.

The detached `verify` routine does not run the producer. It independently
validates every owned piece against its declared pattern and earlier rows,
pairwise disjointness, count and first witness, uncovered pieces against all
rows, and exact volume conservation across the finite universe. Disjoint
subsets with total universe volume form a complete partition. A separate
work budget bounds the check; exhaustion returns inconclusive. Tests cover
1,024 independent reports and reject altered ownership, missing pieces,
false witnesses, duplicates and changed universes.

`coalesce` verifies the original report, then repeatedly merges disjoint
boxes that differ in one coordinate, and independently verifies the result.
Lexical pair selection and sorted pieces are deterministic; the result is
a fixed point, not a claim of globally minimum cover. The shared work budget
includes both verifications and every attempted merge. A separate exhaustive
2×3 study compares every owned and uncovered point on 32,768 matrices and
checks idempotence and exact cutoff. 3,456 matrices produce a shorter cover.

GCP1 is a bounded deterministic binary envelope binding the universe, ordered
patterns, all owned and uncovered boxes, counts and first witnesses. Each
group is canonically sorted; decode rejects incomplete or noncanonical
envelopes. Decoding is never proof: `replay_envelope` independently verifies
containment, disjointness, ownership and total volume against the embedded
patterns. The native suite round-trips and replays 1,024 distinct matrices,
rejects truncation, trailing bytes, changed pattern and wrong ownership.

## Standalone native command and scale acceptance

Build `dune build study/coverage/coverage_cli.exe`. `ANALYZE`, `PROVE`,
`REPLAY` and `COMPACT` accept an explicit nonnegative work budget; the
first two read GCI1 lines (header, comma-separated dimension sizes, then
ordered mask rows), the latter two read canonical GCP1 hex. `PROVE` and
`COMPACT` write only complete envelopes; exit 1 rejects a structurally
valid false claim, exit 2 is invalid input, and exit 3 is inconclusive.
The installed CLI is tested outside the checkout against an independently
constructed 62-byte fixture, deterministic proof and compaction replay.
A closed-form eight-dimensional control checks all 16,777,216 abstract
points by exact volume and independently checked compressed boxes, not by
claiming actual language exhaustiveness. An overlapping 5D control is also
checked by direct finite enumeration.

## Standalone source package

`bash study/coverage/verify-package.sh` writes a deterministic source archive
with an explicit 13-input manifest and derived minimal Dune project. It
extracts the sources outside the checkout, builds and runs the standalone
native OCaml checks, exercises the relocated CLI, repacks the extracted
sources and compares exact bytes. The archive contains the mathematical
study rather than the actual compiler or VM. No external dependency is
needed beyond OCaml and Dune installed for the study.
