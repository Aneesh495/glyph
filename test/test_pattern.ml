open Alcotest

let compile_src src =
  match Parser.parse_program src with
  | Error e -> fail ("parse failed: " ^ e.Parser.message)
  | Ok prog ->
      let hir = Desugar.desugar_program prog in
      Pattern.compile_program hir

let rec has_switch_lit (e : Hir.expr) =
  match e with
  | Hir.Switch_lit _ -> true
  | Hir.Let (_, _, body, _) -> has_switch_lit body
  | Hir.Fun (_, body, _) -> has_switch_lit body
  | _ -> false

let rec has_switch_ctor (e : Hir.expr) =
  match e with
  | Hir.Switch_ctor _ -> true
  | Hir.Let (_, _, body, _) -> has_switch_ctor body
  | Hir.Fun (_, body, _) -> has_switch_ctor body
  | _ -> false

let test_switch_lit () =
  let src = "let f x = match x with | 0 -> 10 | 1 -> 20 | _ -> 30" in
  let hir = compile_src src in
  match List.hd hir.Hir.items with
  | Hir.Toplevel_fun { body; _ } ->
      check bool "has switch_lit" true (has_switch_lit body)
  | _ -> fail "expected toplevel fun"

let test_switch_ctor () =
  let src = "type Option a = None | Some a\nlet f x = match x with | None -> 0 | Some y -> y" in
  let hir = compile_src src in
  match List.find_map (function Hir.Toplevel_fun { body; _ } -> Some body | _ -> None) hir.Hir.items with
  | Some body ->
      check bool "has switch_ctor" true (has_switch_ctor body)
  | None -> fail "expected toplevel fun"

let test_exhaustiveness () =
  let u = [ { Hir.ctor_name = Ident.Intern.intern "A"; ctor_tag = 0; ctor_arity = 0; ctor_type = None };
            { Hir.ctor_name = Ident.Intern.intern "B"; ctor_tag = 1; ctor_arity = 0; ctor_type = None } ] in
  let arm_a = { Hir.arm_pat = Hir.Pat_ctor (List.hd u, [], Span.dummy); arm_guard = None; arm_body = Hir.Atom (Hir.Atom_lit (Hir.Lit_int 1), Span.dummy); arm_span = Span.dummy } in
  let arm_b = { Hir.arm_pat = Hir.Pat_ctor (List.nth u 1, [], Span.dummy); arm_guard = None; arm_body = Hir.Atom (Hir.Atom_lit (Hir.Lit_int 2), Span.dummy); arm_span = Span.dummy } in
  check bool "exhaustive with A and B" true (Pattern.is_exhaustive ~universe:u [ arm_a; arm_b ]);
  check bool "not exhaustive with only A" false (Pattern.is_exhaustive ~universe:u [ arm_a ])

let test_alias_wildcard_in_literal_cases () =
  let span = Span.dummy in
  let scrut = Ident.fresh "scrut" and alias = Ident.fresh "alias" in
  let arm pat body =
    { Hir.arm_pat = pat; arm_guard = None; arm_body = body; arm_span = span }
  in
  let zero = arm (Hir.Pat_lit (Hir.Lit_int 0, span))
      (Hir.Atom (Hir.Atom_lit (Hir.Lit_int 99), span)) in
  let fallback = arm (Hir.Pat_as (Hir.Pat_any span, alias, span))
      (Hir.Atom (Hir.Atom_var alias, span)) in
  let binds_alias = function
    | Hir.Let (bound, Hir.Atom (Hir.Atom_var value, _),
               Hir.Atom (Hir.Atom_var result, _), _) ->
        Ident.equal bound alias && Ident.equal value scrut && Ident.equal result alias
    | _ -> false
  in
  (match Pattern.compile_match ~scrutinee:(Hir.Atom_var scrut)
           [ zero; fallback ] ~span with
  | Hir.Switch_lit (_, [ (_, Hir.Atom (Hir.Atom_lit (Hir.Lit_int 99), _)) ],
                     Some default, _) ->
      check bool "default wildcard keeps alias" true (binds_alias default)
  | _ -> fail "expected literal and default decision branches");
  (match Pattern.compile_match ~scrutinee:(Hir.Atom_var scrut)
           [ fallback; zero ] ~span with
  | Hir.Switch_lit (_, [ (_, branch) ], Some default, _) ->
      check bool "first wildcard keeps alias inside selected branch" true (binds_alias branch);
      check bool "first wildcard keeps alias in default" true (binds_alias default)
  | _ -> fail "expected wildcard/literal branches")

let test_alias_wildcard_in_structured_cases () =
  let span = Span.dummy in
  let scrut = Ident.fresh "scrut" and alias = Ident.fresh "alias" in
  let arm pat =
    { Hir.arm_pat = pat; arm_guard = None;
      arm_body = Hir.Atom (Hir.Atom_var alias, span); arm_span = span }
  in
  let fallback = arm (Hir.Pat_as (Hir.Pat_any span, alias, span)) in
  let ctor = { Hir.ctor_name = Ident.Intern.intern "A"; ctor_tag = 0;
               ctor_arity = 1; ctor_type = None } in
  let rec keeps_alias = function
    | Hir.Let (bound, Hir.Atom (Hir.Atom_var value, _), _, _)
      when Ident.equal bound alias && Ident.equal value scrut -> true
    | Hir.Let (_, _, body, _) -> keeps_alias body
    | _ -> false
  in
  (match Pattern.compile_match ~scrutinee:(Hir.Atom_var scrut)
           [ fallback; arm (Hir.Pat_ctor (ctor, [ Hir.Pat_any span ], span)) ] ~span with
  | Hir.Switch_ctor (_, [ (_, _, branch) ], Some default, _) ->
      check bool "constructor branch keeps alias" true (keeps_alias branch);
      check bool "constructor default keeps alias" true (keeps_alias default)
  | _ -> fail "expected constructor branches");
  let tuple = Hir.Pat_tuple ([ Hir.Pat_any span; Hir.Pat_any span ], span) in
  check bool "tuple specialization keeps alias" true
    (keeps_alias (Pattern.compile_match ~scrutinee:(Hir.Atom_var scrut)
                    [ fallback; arm tuple ] ~span))


let test_guarded_fallthrough_tree () =
  let span = Span.dummy in
  let scrut = Ident.fresh "scrut" in
  let int i = Hir.Atom (Hir.Atom_lit (Hir.Lit_int i), span) in
  let guard =
    Hir.Seq (Hir.Prim (Hir.Prim_print_int, [ Hir.Atom_lit (Hir.Lit_int 7) ], span),
             Hir.Atom (Hir.Atom_lit (Hir.Lit_bool false), span), span)
  in
  let first =
    { Hir.arm_pat = Hir.Pat_or (Hir.Pat_any span, Hir.Pat_any span, span);
      arm_guard = Some guard; arm_body = int 99; arm_span = span }
  in
  let later =
    { Hir.arm_pat = Hir.Pat_any span; arm_guard = None;
      arm_body = int 42; arm_span = span }
  in
  check bool "a guarded wildcard alone is not unconditionally exhaustive" false
    (Pattern.is_exhaustive ~universe:[] [ first ]);
  check bool "unguarded fallback makes coverage unconditional" true
    (Pattern.is_exhaustive ~universe:[] [ first; later ]);
  match Pattern.compile_match ~scrutinee:(Hir.Atom_var scrut) [ first; later ] ~span with
  | Hir.Let (temp, actual_guard, Hir.If (Hir.Atom_var cond, selected, fallback, _), _) ->
      check bool "actual guard expression evaluated" true (actual_guard = guard);
      check bool "guard temporary controls branch" true (Ident.equal temp cond);
      check bool "selected arm is preserved" true (selected = int 99);
      check bool "false guard skips all alternatives of same source arm" true (fallback = int 42)
  | _ -> fail "expected explicit guard evaluation and later-arm fallback"

let tests =
  [
    ("switch_lit", `Quick, test_switch_lit);
    ("switch_ctor", `Quick, test_switch_ctor);
    ("exhaustiveness", `Quick, test_exhaustiveness);
    ("guarded_fallthrough_tree", `Quick, test_guarded_fallthrough_tree);
    ("alias_wildcard", `Quick, test_alias_wildcard_in_literal_cases);
    ("alias_structured", `Quick, test_alias_wildcard_in_structured_cases);
  ]
