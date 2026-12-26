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
