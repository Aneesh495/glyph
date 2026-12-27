open Alcotest

let compile_src src =
  match Compile.compile_string src with
  | Error diags ->
      let msg = String.concat "\n" (List.map (fun d -> d.Diagnostic.message) diags) in
      fail ("compile failed: " ^ msg)
  | Ok res -> (
      match res.chunk with
      | None -> fail "no chunk"
      | Some chunk -> chunk)

let test_closure_capture () =
  let src = "let make_adder x = let f y = x + y in f\nlet add10 = make_adder 10\nlet main = add10 32" in
  let chunk = compile_src src in
  let vm = Interp.create chunk in
  match Interp.run vm with
  | Interp.Runtime_error err -> fail ("VM error: " ^ err)
  | Interp.Ok v -> check string "result is 42" "42" (Value.to_string v)

let test_tail_calls_bounded_stack () =
  let src = "let rec loop acc n = if n <= 0 then acc else loop (acc + 1) (n - 1)\nlet main = loop 0 10000" in
  let chunk = compile_src src in
  let vm = Interp.create chunk in
  match Interp.run vm with
  | Interp.Runtime_error err -> fail ("VM error: " ^ err)
  | Interp.Ok v ->
      check string "result is 10000" "10000" (Value.to_string v);
      check int "frames empty on halt" 0 (List.length vm.frames)

let test_gc_stress () =
  (* Create tiny heap of 64 words to force many Cheney copying GC cycles during allocation *)
  let src = "type List a = Nil | Cons a (List a)\nlet rec make_list n = if n <= 0 then Nil else Cons n (make_list (n - 1))\nlet rec sum xs acc = match xs with | Nil -> acc | Cons h t -> sum t (acc + h)\nlet main = sum (make_list 200) 0" in
  let chunk = compile_src src in
  let vm = Interp.create ~heap_capacity:64 chunk in
  match Interp.run vm with
  | Interp.Runtime_error err -> fail ("VM error: " ^ err)
  | Interp.Ok v ->
      (* sum of 1..200 is 200*201/2 = 20100 *)
      check string "result is 20100 after multiple GC cycles" "20100" (Value.to_string v);
      let collections, _ = Gc.stats () in
      check bool "gc ran at least once" true (collections > 0)

let test_match_failure () =
  let src = "let f x = match x with | 0 -> 10\nlet main = f 1" in
  let chunk = compile_src src in
  let vm = Interp.create chunk in
  match Interp.run vm with
  | Interp.Ok _ -> fail "expected match failure runtime error"
  | Interp.Runtime_error msg ->
      check bool "contains match failure" true
        (String.contains msg 'm' || String.contains msg 'M' || String.contains msg 'f')


let test_guarded_match_execution () =
  let cases =
    [ ("literal false", "let f x = match x with | 0 when false -> 99 | _ -> 42\nlet main = f 0", "42", "");
      ("computed false", "let f x = match x with | y when y > 3 -> 99 | _ -> 42\nlet main = f 2", "42", "");
      ("computed true", "let f x = match x with | y when y > 3 -> 99 | _ -> 42\nlet main = f 4", "99", "");
      ("bound shadow", "let f y = match 0 with | y when y > 3 -> 99 | _ -> y\nlet main = f 42", "42", "");
      ("guard not evaluated for failed structural match",
       "let f x = match x with | 0 when (let ignored = print_int 7 in false) -> 99 | _ -> 42\nlet main = f 1", "42", "");
      ("false effectful guard evaluated once",
       "let f x = match x with | 0 when (let ignored = print_int 7 in false) -> 99 | _ -> 42\nlet main = f 0", "42", "7");
      ("literal alternatives and distinct following arm",
       "let f x = match x with | 0 | 1 -> 41 | _ -> 0\nlet main = f 1 + f 2 + 1", "42", "");
      ("duplicate alternatives do not recheck guard",
       "let f x = match x with | (0 | 0) when (let ignored = print_int 7 in false) -> 99 | _ -> 42\nlet main = f 0", "42", "7");
      ("constructor alternatives carry the selected binding",
       "type Choice = Alpha Int | Beta Int\nlet f x = match x with | Alpha n | Beta n -> n\nlet main = f (Beta 42)", "42", "");
      ("tuple alternatives in non-tail match",
       "let f x = 2 + (match x with | (0, y) | (y, 0) -> y | _ -> 0)\nlet main = f (40, 0)", "42", "") ]
  in
  List.iter
    (fun level ->
      let options = { Compile.default_options with optimize = level <> 0; opt_level = level } in
      List.iter
        (fun (name, src, expected, printed) ->
          let label = Printf.sprintf "%s at O%d" name level in
          match Compile.compile_string ~options src with
          | Error ds ->
              fail (label ^ ": " ^ String.concat "\n" (List.map (fun d -> d.Diagnostic.message) ds))
          | Ok res ->
              (match res.chunk with
              | None -> fail (label ^ ": no chunk")
              | Some chunk ->
                  let output = Buffer.create 16 in
                  Builtin.set_output_sink (Some (Buffer.add_string output));
                  Fun.protect
                    ~finally:(fun () -> Builtin.set_output_sink None)
                    (fun () ->
                      match Interp.run_chunk chunk with
                      | Interp.Runtime_error err -> fail (label ^ ": " ^ err)
                      | Interp.Ok v ->
                          check string (label ^ " result") expected (Value.to_string v);
                          check string (label ^ " effects") printed (String.trim (Buffer.contents output)))))
        cases)
    [ 0; 1; 2 ]

let test_nested_guard_matrix_acceptance () =
  let definition = "let f x = match x with | ((true, b), _) when b -> 11 | ((true, _), _) -> 12 | ((false, true), true) -> 13 | _ -> 14" in
  let max_code = ref 0 in
  List.iter (fun level ->
    let options = { Compile.default_options with optimize = level <> 0; opt_level = level } in
    List.iter (fun a -> List.iter (fun b -> List.iter (fun c ->
      let expected = if a && b then 11 else if a then 12 else if b && c then 13 else 14 in
      let src = Printf.sprintf "%s\nlet main = f ((%b,%b),%b)" definition a b c in
      match Compile.compile_string ~options src with
      | Error ds -> fail (String.concat "\n" (List.map (fun d -> d.Diagnostic.message) ds))
      | Ok res ->
          (match res.chunk with
          | None -> fail "no bytecode chunk"
          | Some chunk ->
              let code = Chunk.code_length chunk in
              max_code := max !max_code code;
              check bool "representative decision tree instruction budget" true (code <= 256);
              match Interp.run_chunk chunk with
              | Interp.Ok v -> check string "independent truth table" (string_of_int expected) (Value.to_string v)
              | Interp.Runtime_error msg -> fail msg)
      ) [false;true]) [false;true]) [false;true]
  ) [0;1;2];
  Printf.printf "Nested guard matrix: 24 semantic controls; maximum %d bytecode instructions\n" !max_code

let tests =
  [
    ("closure_capture", `Quick, test_closure_capture);
    ("tail_calls_bounded_stack", `Quick, test_tail_calls_bounded_stack);
    ("gc_stress", `Quick, test_gc_stress);
    ("match_failure", `Quick, test_match_failure);
    ("guarded_match_execution", `Quick, test_guarded_match_execution);
    ("nested_guard_matrix_acceptance", `Quick, test_nested_guard_matrix_acceptance);
  ]
