open Alcotest

let test_parse_let () =
  let src = "let x = 42" in
  match Parser.parse_program src with
  | Error _ -> fail "failed to parse let"
  | Ok prog ->
      check int "1 item" 1 (List.length prog.Ast.items);
      (match List.hd prog.Ast.items with
      | Ast.Item_let lb ->
          check string "name is x" "x" (Ident.name lb.Ast.lb_name);
          check bool "not rec" false lb.Ast.lb_rec
      | _ -> fail "expected Item_let")

let test_parse_precedence () =
  let src = "let x = 1 + 2 * 3" in
  match Parser.parse_program src with
  | Error _ -> fail "failed to parse precedence"
  | Ok prog ->
      (match List.hd prog.Ast.items with
      | Ast.Item_let lb ->
          (match lb.Ast.lb_body.Ast.expr_desc with
          | Ast.Expr_bin (Token.Op_add, _lhs, rhs) ->
              (match rhs.Ast.expr_desc with
              | Ast.Expr_bin (Token.Op_mul, _, _) -> ()
              | _ -> fail "expected multiplication to bind tighter than addition")
          | _ -> fail "expected outer addition")
      | _ -> fail "expected Item_let")

let test_parse_match () =
  let src = "let f x = match x with | 0 -> 1 | _ -> 2" in
  match Parser.parse_program src with
  | Error _ -> fail "failed to parse match"
  | Ok prog ->
      (match List.hd prog.Ast.items with
      | Ast.Item_fn lb | Ast.Item_let lb ->
          (match lb.Ast.lb_body.Ast.expr_desc with
          | Ast.Expr_match (_, cases) ->
              check int "2 cases" 2 (List.length cases)
          | _ -> fail "expected Expr_match")
      | _ -> fail "expected let binding")

let test_parse_adt () =
  let src = "type List a = Nil | Cons a (List a)" in
  match Parser.parse_program src with
  | Error _ -> fail "failed to parse adt"
  | Ok prog ->
      (match List.hd prog.Ast.items with
      | Ast.Item_type td ->
          check string "name is List" "List" (Ident.name td.Ast.td_name);
          check int "2 constructors" 2 (List.length td.Ast.td_ctors)
      | _ -> fail "expected Item_type")

let test_parse_syntax_error () =
  let src = "let x = " in
  match Parser.parse_program src with
  | Error _ -> ()
  | Ok _ -> fail "expected syntax error for incomplete let"

let test_or_pattern_precedence () =
  let cases source =
    match Parser.parse_program source with
    | Error e -> fail ("parse failed: " ^ e.Parser.message)
    | Ok prog ->
        (match List.hd prog.Ast.items with
        | Ast.Item_let lb | Ast.Item_fn lb ->
            (match lb.Ast.lb_body.Ast.expr_desc with
            | Ast.Expr_match (_, cs) -> cs
            | _ -> fail "expected match")
        | _ -> fail "expected binding")
  in
  let cs = cases "let f x = match x with | 0 | 1 | 2 -> 3 | _ -> 4" in
  check int "two arms, not four" 2 (List.length cs);
  (match (List.hd cs).Ast.case_pat.Ast.pat_desc with
  | Ast.Pat_or (_, { Ast.pat_desc = Ast.Pat_or (_, _); _ }) -> ()
  | _ -> fail "expected right-associated alternatives");
  let cs = cases "let f x = match x with | h :: t as xs | (h :: t) as xs -> 1 | _ -> 0" in
  (match (List.hd cs).Ast.case_pat.Ast.pat_desc with
  | Ast.Pat_or ({ Ast.pat_desc = Ast.Pat_as ({ Ast.pat_desc = Ast.Pat_ctor (_, [_;_]); _ }, _); _ },
                { Ast.pat_desc = Ast.Pat_as ({ Ast.pat_desc = Ast.Pat_ctor (_, [_;_]); _ }, _); _ }) -> ()
  | _ -> fail "cons and alias must bind before alternatives");
  match Parser.parse_program "let f x = match x with | 0 | -> 1" with
  | Error _ -> ()
  | Ok _ -> fail "missing alternative must be rejected"

let test_pattern_source_spans () =
  let src = "let f x = match x with | Cons(1, 2) -> 3 | (3, 4) -> 5 | () -> 0 | (y) -> 7" in
  match Parser.parse_program src with
  | Error e -> fail ("parse failed: " ^ e.Parser.message)
  | Ok prog ->
      (match List.hd prog.Ast.items with
      | Ast.Item_let lb | Ast.Item_fn lb ->
          (match lb.Ast.lb_body.Ast.expr_desc with
          | Ast.Expr_match (_, cs) ->
              check (list string) "complete pattern slices"
                ["Cons(1, 2)"; "(3, 4)"; "()"; "(y)"]
                (List.map (fun c -> Span.slice ~source:src c.Ast.case_pat.Ast.pat_span) cs)
          | _ -> fail "expected match")
      | _ -> fail "expected binding")

let tests =
  [
    ("parse_let", `Quick, test_parse_let);
    ("pattern_source_spans", `Quick, test_pattern_source_spans);
    ("parse_precedence", `Quick, test_parse_precedence);
    ("or_pattern_precedence", `Quick, test_or_pattern_precedence);
    ("parse_match", `Quick, test_parse_match);
    ("parse_adt", `Quick, test_parse_adt);
    ("parse_syntax_error", `Quick, test_parse_syntax_error);
  ]
