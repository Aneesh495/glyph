(** Standalone mathematical coverage CLI. Does not invoke Glyph's compiler. *)
open Finite_coverage

let read_bounded () =
  let b = Buffer.create 128 and chunk = Bytes.create 4096 in
  let rec loop () =
    let n = input stdin chunk 0 (Bytes.length chunk) in
    if n = 0 then Some (Buffer.contents b)
    else if Buffer.length b + n > 200002 then None
    else (Buffer.add_subbytes b chunk 0 n; loop ())
  in loop ()

let natural s =
  match int_of_string_opt s with
  | Some n when n >= 0 && string_of_int n = s -> Some n
  | _ -> None

let numbers line =
  let tokens = String.split_on_char ',' line in
  let rec loop = function
    | [] -> Some []
    | t :: rest -> match natural t,loop rest with
      | Some n,Some tail -> Some (n::tail)
      | _ -> None
  in if List.length tokens > 8 then None else loop tokens

let input_matrix text =
  let rows = String.split_on_char '\n' text in
  let rows = match List.rev rows with ""::tail -> List.rev tail | _ -> rows in
  match rows with
  | "GCI1"::dims::patterns when List.length patterns <= 256 ->
      let rec read = function
        | [] -> Some []
        | line::rest -> match numbers line,read rest with
          | Some p,Some tail -> Some (p::tail)
          | _ -> None in
      begin match numbers dims, read patterns with
      | Some dims,Some patterns -> Some (dims,patterns)
      | _ -> None
      end
  | _ -> None

let hex bytes =
  let b = Buffer.create (2 * Bytes.length bytes) in
  Bytes.iter (fun c -> Buffer.add_string b (Printf.sprintf "%02x" (Char.code c))) bytes;
  Buffer.contents b

let unhex text =
  let s = String.trim text in
  if String.length s mod 2 <> 0 || String.length s > 200000 then None else
  let digit = function
    | '0'..'9' as c -> Char.code c - Char.code '0'
    | 'a'..'f' as c -> Char.code c - Char.code 'a' + 10
    | _ -> -1 in
  let output = Bytes.create (String.length s / 2) in
  let valid = ref true in
  for i = 0 to Bytes.length output - 1 do
    let a = digit s.[2*i] and b = digit s.[2*i+1] in
    if a < 0 || b < 0 then valid := false
    else Bytes.set output i (Char.chr (16*a+b))
  done;
  if !valid then Some output else None

let emit_envelope e =
  match encode_envelope e with
  | None -> 2
  | Some data -> print_endline (hex data); 0

let point = function
  | None -> "-"
  | Some values -> String.concat "," (List.map string_of_int values)

let show_report r =
  Printf.printf "complete uncovered=%Ld witness=%s work=%d\n"
    r.uncovered_count (point r.uncovered_witness) r.work;
  List.iteri (fun i row ->
    Printf.printf "row=%d owned=%Ld witness=%s pieces=%d\n"
      i row.owned (point row.witness) (List.length row.pieces)) r.rows

let run command budget text =
  match command with
  | "ANALYZE" | "PROVE" ->
      begin match input_matrix text with
      | None -> 2
      | Some (dims,patterns) ->
          match analyze ~dims ~patterns ~budget with
          | Invalid -> 2
          | Unknown _ -> 3
          | Complete report ->
              if command = "PROVE" then emit_envelope {dims;patterns;report}
              else (show_report report; 0)
      end
  | "REPLAY" | "COMPACT" ->
      begin match unhex text with
      | None -> 2
      | Some data ->
          match decode_envelope data with
          | None -> 2
          | Some e ->
              if command = "REPLAY" then
                begin match verify ~dims:e.dims ~patterns:e.patterns ~report:e.report ~budget with
                | Verified n -> Printf.printf "verified work=%d\n" n; 0
                | Rejected _ -> 1
                | Inconclusive _ -> 3
                end
              else
                begin match coalesce ~dims:e.dims ~patterns:e.patterns ~report:e.report ~budget with
                | Compacted result -> emit_envelope {e with report=result.report}
                | Compact_rejected _ -> 1
                | Compact_unknown _ -> 3
                end
      end
  | _ -> 2

let () =
  let code =
    if Array.length Sys.argv <> 3 then 2 else
      match natural Sys.argv.(2),read_bounded () with
      | Some budget,Some text when budget <= 10000000 ->
          run Sys.argv.(1) budget text
      | _ -> 2 in
  if code <> 0 then Printf.eprintf "coverage study status=%d\n" code;
  exit code
