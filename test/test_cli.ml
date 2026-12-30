open Alcotest

let project_root =
  let rec find dir =
    if Sys.file_exists (Filename.concat dir "dune-project") then dir
    else
      let parent = Filename.dirname dir in
      if parent = dir then "."
      else find parent
  in
  find (Sys.getcwd ())

let resolve_path p =
  if Sys.file_exists p then p
  else
    let p' = Filename.concat project_root p in
    if Sys.file_exists p' then p' else p

let cli =
  let candidates =
    [
      resolve_path "_build/default/bin/glyph_cli.exe";
      resolve_path "bin/glyph_cli.exe";
      "_build/default/bin/glyph_cli.exe";
      "bin/glyph_cli.exe";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some path -> path
  | None -> "_build/default/bin/glyph_cli.exe"

let run_cmd cmd =
  let code = Sys.command cmd in
  code

let test_cli_parse () =
  let fib = resolve_path "examples/fib.gl" in
  let err_fixture = resolve_path "test/fixtures/type_error.gl" in
  let code = run_cmd (Printf.sprintf "%s parse %s > /dev/null 2>&1" cli fib) in
  check int "parse fib succeeds" 0 code;
  let err_code = run_cmd (Printf.sprintf "%s parse %s > /dev/null 2>&1" cli err_fixture) in
  check int "parse type_error succeeds (syntactically valid)" 0 err_code

let test_cli_typecheck () =
  let fib = resolve_path "examples/fib.gl" in
  let err_fixture = resolve_path "test/fixtures/type_error.gl" in
  let code = run_cmd (Printf.sprintf "%s typecheck %s > /dev/null 2>&1" cli fib) in
  check int "typecheck fib succeeds" 0 code;
  let err_code = run_cmd (Printf.sprintf "%s typecheck %s > /dev/null 2>&1" cli err_fixture) in
  check bool "typecheck error exits non-zero" true (err_code <> 0)

let test_cli_compile_and_disasm () =
  let fib = resolve_path "examples/fib.gl" in
  let tmp = Filename.temp_file "glyph_test" ".gbc" in
  let code = run_cmd (Printf.sprintf "%s compile %s -o %s > /dev/null 2>&1" cli fib tmp) in
  check int "compile fib succeeds" 0 code;
  check bool "gbc exists" true (Sys.file_exists tmp);
  let dis_code = run_cmd (Printf.sprintf "%s disasm %s > /dev/null 2>&1" cli tmp) in
  check int "disasm succeeds" 0 dis_code;
  let run_gbc_code = run_cmd (Printf.sprintf "%s run %s > /dev/null 2>&1" cli tmp) in
  check int "run gbc succeeds" 0 run_gbc_code;
  if Sys.file_exists tmp then Sys.remove tmp

let test_cli_run () =
  let fib = resolve_path "examples/fib.gl" in
  let err_fixture = resolve_path "test/fixtures/type_error.gl" in
  let code = run_cmd (Printf.sprintf "%s run %s > /dev/null 2>&1" cli fib) in
  check int "run fib succeeds" 0 code;
  let err_code = run_cmd (Printf.sprintf "%s run %s > /dev/null 2>&1" cli err_fixture) in
  check bool "run type_error exits non-zero" true (err_code <> 0)

let test_cli_coverage () =
  let input = Filename.temp_file "glyph_coverage" ".gl" in
  let output = Filename.temp_file "glyph_coverage" ".txt" in
  let write text = let oc = open_out input in output_string oc text; close_out oc in
  let read () =
    let ic = open_in output in
    Fun.protect ~finally:(fun () -> close_in ic)
      (fun () -> really_input_string ic (in_channel_length ic)) in
  let run args = run_cmd (Printf.sprintf "%s coverage %s %s > %s 2>&1"
    (Filename.quote cli) args (Filename.quote input) (Filename.quote output)) in
  Fun.protect ~finally:(fun () -> Sys.remove input; Sys.remove output) (fun () ->
    write "let f x = match x with | true when false -> 1 | false -> 2";
    check int "finite coverage success" 0 (run "");
    check string "exact guarded report"
      "match 1: domain=2 unconditionally_uncovered=1\n  missing: true\n  arm 1: possible_new=1 guarded=true\n  arm 2: possible_new=1 guarded=false\n"
      (read ());
    check int "bounded unknown success" 0 (run "--budget 1");
    check bool "unknown" true (String.starts_with ~prefix:"match 1: unknown" (read ()));
    write "let f x = match x with | 0 -> 1";
    check int "unbounded domain reports unknown" 0 (run "");
    check bool "opaque unknown" true (String.starts_with ~prefix:"match 1: unknown" (read ()));
    check int "integer partition opt-in success" 0 (run "--integer-partitions");
    check string "partition counts and actual witness"
      "match 1: integer_partition_cells=2 unconditionally_uncovered_cells=1\n  missing representative: 1\n  arm 1: possible_new_cells=1 guarded=false\n"
      (read ());
    write "let x = 42";
    check int "no match success" 0 (run "");
    check string "no match report" "no match sites\n" (read ());
    write "let x = 1 + true";
    check bool "invalid program rejected" true (run "" <> 0);
    check bool "invalid budget rejected" true (run "--budget 0" <> 0))

let tests =
  [
    ("cli_parse", `Quick, test_cli_parse);
    ("cli_typecheck", `Quick, test_cli_typecheck);
    ("cli_compile_and_disasm", `Quick, test_cli_compile_and_disasm);
    ("cli_coverage", `Quick, test_cli_coverage);
    ("cli_run", `Quick, test_cli_run);
  ]
