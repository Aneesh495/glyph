open Alcotest

let typecheck_src src =
  match Parser.parse_program src with
  | Error e -> Error [ Parser.error_to_diagnostic e ]
  | Ok prog -> Infer.infer_program prog

let test_hm_infer () =
  let src = "let id x = x\nlet a = id 42\nlet b = id true" in
  match typecheck_src src with
  | Error _ -> fail "expected HM typecheck success"
  | Ok env ->
      check bool "id bound" true (Env.find_value env (Ident.Intern.intern "id") <> None);
      check bool "a bound" true (Env.find_value env (Ident.Intern.intern "a") <> None);
      check bool "b bound" true (Env.find_value env (Ident.Intern.intern "b") <> None)

let test_rec_fun () =
  let src = "let rec fact n = if n <= 1 then 1 else n * fact (n - 1)" in
  match typecheck_src src with
  | Error _ -> fail "expected recursive function typecheck success"
  | Ok _ -> ()

let test_adt () =
  let src = "type Tree = Leaf Int | Node Tree Tree\nlet rec depth t = match t with | Leaf _ -> 1 | Node l r -> depth l + depth r" in
  match typecheck_src src with
  | Error _ -> fail "expected ADT typecheck success"
  | Ok _ -> ()

let test_mismatch_error () =
  let src = "let x = 1 + true" in
  match typecheck_src src with
  | Error diags -> check bool "has errors" true (List.length diags > 0)
  | Ok _ -> fail "expected type mismatch error"

let test_unbound_error () =
  let src = "let x = undefined_var + 1" in
  match typecheck_src src with
  | Error diags -> check bool "has errors" true (List.length diags > 0)
  | Ok _ -> fail "expected unbound var error"

let test_occurs_check () =
  let src = "let f x = x x" in
  match typecheck_src src with
  | Error diags -> check bool "has errors" true (List.length diags > 0)
  | Ok _ -> fail "expected occurs check error"


let coverage_src_with_checks ?(budget=4096) ?(integer_partitions=false) src =
  match Parser.parse_program src with
  | Error e -> fail ("parse: " ^ e.Parser.message)
  | Ok prog ->
      (match Infer.infer_program_with_matches prog with
      | Error ds -> fail ("types: " ^ String.concat "\n" (List.map (fun d -> d.Diagnostic.message) ds))
      | Ok (_, [ site ]) -> Coverage.analyze_with_match_checks ~budget ~integer_partitions site
      | Ok _ -> fail "expected one actual match site")
let coverage_src ?(budget=4096) ?(integer_partitions=false) src =
  fst (coverage_src_with_checks ~budget ~integer_partitions src)
let test_typed_match_coverage () =
  (match coverage_src "let f x = match x with | true -> 1" with
  | Coverage.Complete { domain_size; unconditionally_uncovered; first_uncovered; _ } ->
      check int "Bool domain" 2 domain_size;
      check int "one missing" 1 unconditionally_uncovered;
      check bool "false witness" true (first_uncovered = Some (Coverage.Bool false))
  | _ -> fail "expected finite Bool");
  (match coverage_src "type Choice = Alpha | Beta\nlet f x = match x with | Alpha -> 1 | Beta -> 2 | Alpha -> 3" with
  | Coverage.Complete { domain_size; rows; unconditionally_uncovered; _ } ->
      check int "sum domain" 2 domain_size;
      check int "fully covered" 0 unconditionally_uncovered;
      check (list int) "first-match structural ownership" [1;1;0]
        (List.map (fun r -> r.Coverage.possible_new_values) rows)
  | _ -> fail "expected finite variant");
  (match coverage_src "let f x = match x with | Some true -> 1 | None -> 2 | Some false when false -> 3" with
  | Coverage.Complete { domain_size; unconditionally_uncovered; first_uncovered; rows; _ } ->
      check int "Option Bool domain" 3 domain_size;
      check int "guard does not establish coverage" 1 unconditionally_uncovered;
      check (list int) "possible new values for guard" [1;1;1]
        (List.map (fun r -> r.Coverage.possible_new_values) rows);
      check string "present false witness" "Some(false)"
        (Coverage.render_value (Option.get first_uncovered))
  | _ -> fail "expected polymorphic finite variant");
  (match coverage_src "let f x = match x with | (true, _) -> 1 | (false, true) -> 2" with
  | Coverage.Complete { domain_size; unconditionally_uncovered; first_uncovered; _ } ->
      check int "tuple domain" 4 domain_size;
      check int "one tuple missing" 1 unconditionally_uncovered;
      check string "tuple witness" "(false, false)"
        (Coverage.render_value (Option.get first_uncovered))
  | _ -> fail "expected finite tuple");
  (match coverage_src "let f x = match x with | Nil -> 0 | Cons true xs -> 1" with
  | Coverage.Unknown _ -> ()
  | _ -> fail "recursive types must abstain");
  (match coverage_src ~budget:3 "let f x = match x with | (true, true) -> 1 | (false, false) -> 2" with
  | Coverage.Unknown _ -> ()
  | _ -> fail "budget exhaustion must abstain")

let test_or_pattern_binding_sets () =
  let good = "type Choice = Alpha Int | Beta Int\nlet f x = match x with | Alpha n | Beta n -> n" in
  (match typecheck_src good with
  | Ok _ -> ()
  | Error _ -> fail "same alternative bindings must typecheck");
  let bad = "type Choice = Alpha Int | Beta Int\nlet f x = match x with | Alpha a | Beta b -> 0" in
  match typecheck_src bad with
  | Ok _ -> fail "different alternative binding names accepted"
  | Error ds ->
      check bool "specific or-pattern diagnostic" true
        (List.exists (fun d -> String.starts_with ~prefix:"or-pattern" d.Diagnostic.message) ds)

let test_literal_finite_coverage_oracle () =
  (* All nonempty masks over four Boolean pairs, with two source rows and
     independent guard flags. Literal masks encode semantics without using
     Coverage.matches or its enumeration. *)
  let values = ["(false, false)"; "(false, true)"; "(true, false)"; "(true, true)"] in
  let pat mask =
    List.filteri (fun i _ -> mask land (1 lsl i) <> 0) values |> String.concat " | "
  in
  let count mask = List.length (List.filteri (fun i _ -> mask land (1 lsl i) <> 0) values) in
  let old_checks = ref 0 and new_checks = ref 0 in
  for a = 1 to 15 do
    for b = 1 to 15 do
      List.iter (fun ga -> List.iter (fun gb ->
        let guard g = if g then " when false" else "" in
        let source = "let f x = match x with | " ^ pat a ^ guard ga ^
                     " -> 1 | " ^ pat b ^ guard gb ^ " -> 2" in
        let remaining1 = 15 land (lnot (if ga then 0 else a)) in
        let remaining2 = remaining1 land (lnot (if gb then 0 else b)) in
        let report, actual_checks = coverage_src_with_checks source in
        let previous_checks = 4 * (if ga then 1 else 2) + count remaining1 * (if gb then 1 else 2) in
        check int "one predicate per remaining value" (4 + count remaining1) actual_checks;
        old_checks := !old_checks + previous_checks;
        new_checks := !new_checks + actual_checks;
        match report with
        | Coverage.Complete { domain_size; rows; unconditionally_uncovered; _ } ->
            check int "domain" 4 domain_size;
            check (list int) "literal arm masks" [count a; count (b land remaining1)]
              (List.map (fun r -> r.Coverage.possible_new_values) rows);
            check int "literal uncovered mask" (count remaining2) unconditionally_uncovered
        | _ -> fail "Boolean pair domain must be finite") [ false; true ]) [ false; true ]
    done
  done;
  check int "literal prior double-pass count" 9360 !old_checks;
  check int "actual single-pass count" 6240 !new_checks

let test_integer_partition_coverage () =
  let analyze = coverage_src ~integer_partitions:true in
  (match analyze "let f x = match x with | 0 -> 1 | _ -> 2" with
  | Coverage.Integer_partitions { cell_count; rows; unconditionally_uncovered_cells; _ } ->
      check int "literal and complement cells" 2 cell_count;
      check (list int) "ownership cells" [1;1]
        (List.map (fun r -> r.Coverage.possible_new_values) rows);
      check int "fully covered" 0 unconditionally_uncovered_cells
  | _ -> fail "expected exact integer partitions");
  (match analyze "let f x = match x with | (0, true) -> 1 | (1, _) when false -> 2 | (0, false) -> 3" with
  | Coverage.Integer_partitions { cell_count; rows; unconditionally_uncovered_cells; first_uncovered } ->
      check int "integer/Boolean cells" 6 cell_count;
      check (list int) "guarded cells remain possible" [1;2;1]
        (List.map (fun r -> r.Coverage.possible_new_values) rows);
      check int "unconditionally uncovered cells" 4 unconditionally_uncovered_cells;
      check string "concrete uncovered witness" "(1, false)"
        (Coverage.render_value (Option.get first_uncovered))
  | _ -> fail "expected tuple partitions");
  (match analyze "let f x = match x with | Some 0 -> 1 | None -> 2" with
  | Coverage.Integer_partitions { cell_count; unconditionally_uncovered_cells; first_uncovered; _ } ->
      check int "Option integer cells" 3 cell_count;
      check int "one uncovered cell" 1 unconditionally_uncovered_cells;
      check string "complement witness" "Some(1)" (Coverage.render_value (Option.get first_uncovered))
  | _ -> fail "expected variant partitions");
  (match coverage_src ~integer_partitions:true ~budget:1 "let f x = match x with | 0 -> 1" with
  | Coverage.Unknown _ -> ()
  | _ -> fail "partition budget must be enforced");
  (match analyze "let f x = match x with | Nil -> 0 | Cons 0 xs -> 1" with
  | Coverage.Unknown _ -> ()
  | _ -> fail "recursive domain must abstain")

let test_integer_partition_literal_oracle () =
  let count mask =
    List.length (List.filter (fun bit -> mask land (1 lsl bit) <> 0) [0;1;2;3]) in
  let pattern mask =
    List.filter_map (fun i -> if mask land (1 lsl i) <> 0 then Some (string_of_int i) else None)
      [0;1;2] |> String.concat " | " in
  for a = 1 to 7 do
    for b = 1 to 7 do
      if (a lor b) = 7 then
        List.iter (fun ga -> List.iter (fun gb ->
          let guard flag = if flag then " when false" else "" in
          let source = "let f x = match x with | " ^ pattern a ^ guard ga ^
                       " -> 1 | " ^ pattern b ^ guard gb ^ " -> 2" in
          let remaining1 = 15 land (lnot (if ga then 0 else a)) in
          let remaining2 = remaining1 land (lnot (if gb then 0 else b)) in
          match coverage_src ~integer_partitions:true source with
          | Coverage.Integer_partitions r ->
              check int "three literals and complement" 4 r.cell_count;
              check (list int) "literal masks agree" [count a; count (b land remaining1)]
                (List.map (fun row -> row.Coverage.possible_new_values) r.rows);
              check int "uncovered cells" (count remaining2) r.unconditionally_uncovered_cells;
              let witness = List.find (fun i -> remaining2 land (1 lsl i) <> 0) [0;1;2;3] in
              check string "independent witness" (string_of_int witness)
                (Coverage.render_value (Option.get r.first_uncovered))
          | _ -> fail "integer partition oracle expected a finite quotient")
          [false;true]) [false;true]
    done
  done

let test_position_integer_partitions () =
  let analyze = coverage_src ~integer_partitions:true in
  (match analyze "let f x = match x with | (0, 10) -> 1 | (1, _) -> 2 | (_, 20) when false -> 3" with
  | Coverage.Integer_partitions r ->
      check int "independent integer fields" 9 r.cell_count;
      check (list int) "position-specific arm cells" [1;3;2]
        (List.map (fun row -> row.Coverage.possible_new_values) r.rows);
      check int "uncovered field cells" 5 r.unconditionally_uncovered_cells;
      check string "position-specific witness" "(0, 20)"
        (Coverage.render_value (Option.get r.first_uncovered))
  | _ -> fail "expected per-field integer partitions");
  (match analyze "type Choice = Alpha Int | Beta Int\nlet f x = match x with | Alpha 0 -> 1 | Beta 10 -> 2 | Alpha _ when false -> 3" with
  | Coverage.Integer_partitions r ->
      check int "constructor-local atoms" 4 r.cell_count;
      check (list int) "constructor-specific counts" [1;1;1]
        (List.map (fun row -> row.Coverage.possible_new_values) r.rows);
      check int "constructor complements remain" 2 r.unconditionally_uncovered_cells
  | _ -> fail "expected independent variant partitions");
  (match coverage_src ~integer_partitions:true ~budget:64
        "let f x = match x with | (0, 1, 2, 3, 4) -> 1 | _ -> 0" with
  | Coverage.Integer_partitions r ->
      check int "five independent literal fields fit budget" 32 r.cell_count;
      check (list int) "literal tuple and remainder" [1;31]
        (List.map (fun row -> row.Coverage.possible_new_values) r.rows);
      check int "full tuple cover" 0 r.unconditionally_uncovered_cells
  | _ -> fail "independent field refinement should fit the 64-cell budget")

let tests =
  [
    ("hm_infer", `Quick, test_hm_infer);
    ("rec_fun", `Quick, test_rec_fun);
    ("adt", `Quick, test_adt);
    ("mismatch_error", `Quick, test_mismatch_error);
    ("unbound_error", `Quick, test_unbound_error);
    ("or_pattern_binding_sets", `Quick, test_or_pattern_binding_sets);
    ("occurs_check", `Quick, test_occurs_check);
    ("literal_finite_coverage_oracle", `Quick, test_literal_finite_coverage_oracle);
    ("typed_match_coverage", `Quick, test_typed_match_coverage);
    ("integer_partition_coverage", `Quick, test_integer_partition_coverage);
    ("integer_partition_literal_oracle", `Quick, test_integer_partition_literal_oracle);
    ("position_integer_partitions", `Quick, test_position_integer_partitions);
  ]
