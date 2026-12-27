(** Maranget-style pattern match compilation to decision trees. *)

(** Returns the exact bounded expansion row count, or None if the limit
    or structural depth is exceeded. *)
val expansion_rows : limit:int -> Hir.match_arm list -> int option

(** Optional lower work bounds support deterministic diagnostic tests. *)
val compile_match :
  ?row_limit:int -> ?decision_limit:int -> scrutinee:Hir.atom -> Hir.match_arm list -> span:Span.t -> Hir.expr

val compile_expr : Hir.expr -> Hir.expr
val compile_program : Hir.program -> Hir.program

(** Conservative exhaustiveness check given a universe of constructors. *)
val is_exhaustive :
  universe:Hir.ctor_info list -> Hir.match_arm list -> bool
