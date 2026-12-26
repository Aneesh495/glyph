(** Exact, bounded symbolic coverage of finite categorical products. *)

type box = int list
type row = { owned : int64; witness : int list option; pieces : box list }
type report = {
  rows : row list;
  uncovered : box list;
  uncovered_count : int64;
  uncovered_witness : int list option;
  work : int;
}
type outcome = Complete of report | Unknown of int | Invalid

(** Each dimension has one to eight symbols; a row is one bit mask per
    dimension. A zero mask denotes an empty pattern. Ownership is first
    match, not sum of independently matched volumes. Unknown exposes no
    partial certificate. The budget counts box visits and emitted pieces. *)
val analyze : dims:int list -> patterns:box list -> budget:int -> outcome


type verification = Verified of int | Rejected of string | Inconclusive of int

(** Independently check claimed ownership via containment, pairwise
    disjointness, exact cardinality conservation and first witnesses.
    No call to the symbolic producer, and no enumeration of product tuples.
    The producer's work field is informative, not a correctness claim. *)
val verify : dims:int list -> patterns:box list -> report:report ->
  budget:int -> verification


type optimization =
  | Compacted of { report : report; before : int; after : int; optimization_work : int }
  | Compact_unknown of int
  | Compact_rejected of string

(** Verify the supplied report, merge compatible boxes to a deterministic
    fixed point, and independently verify the compressed result. The
    budget includes both checks and all attempted merges. *)
val coalesce : dims:int list -> patterns:box list -> report:report ->
  budget:int -> optimization


type envelope = { dims : int list; patterns : box list; report : report }

(** Canonical bounded GCP1 encoding. Piece order is canonicalized; input
    pattern order is preserved. Structural encoding is not correctness. *)
val encode_envelope : envelope -> bytes option
val decode_envelope : bytes -> envelope option
val replay_envelope : bytes -> budget:int -> verification
