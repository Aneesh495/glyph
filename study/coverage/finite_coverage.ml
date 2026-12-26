(** Independent mathematical coverage of finite categorical products.
    This library is not linked to the Glyph compiler or runtime. *)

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

let universe dims =
  if dims = [] || List.length dims > 8 ||
     List.exists (fun d -> d < 1 || d > 8) dims
  then None
  else Some (List.map (fun d -> (1 lsl d) - 1) dims)

let valid_row full box =
  List.length full = List.length box &&
  List.for_all2 (fun mask limit -> mask >= 0 && mask land limit = mask) box full

let rec popcount x =
  if x = 0 then 0 else 1 + popcount (x land (x - 1))

let volume box =
  List.fold_left (fun count mask ->
    Int64.mul count (Int64.of_int (popcount mask))) 1L box

let intersection a b =
  let common = List.map2 (land) a b in
  if List.exists ((=) 0) common then None else Some common

(* For the first coordinate at which the point leaves the intersection,
   retain earlier intersections, then the difference, then the original
   suffix. These boxes are pairwise disjoint and cover exactly a minus b. *)
let subtract a b =
  match intersection a b with
  | None -> [a]
  | Some common ->
      let rec cut prefix original overlap =
        match original, overlap with
        | [], [] -> []
        | x :: xs, y :: ys ->
            let diff = x land (lnot y) in
            let rest = cut (y :: prefix) xs ys in
            if diff = 0 then rest
            else (List.rev_append prefix (diff :: xs)) :: rest
        | _ -> invalid_arg "box dimension mismatch"
      in
      cut [] a common

let first_point box =
  let rec bit mask i =
    if mask land (1 lsl i) <> 0 then i else bit mask (i + 1)
  in
  List.map (fun m -> bit m 0) box

let witness pieces =
  List.fold_left (fun best box ->
    let point = first_point box in
    match best with
    | None -> Some point
    | Some prior -> Some (min prior point)) None pieces

let total pieces =
  List.fold_left (fun n box -> Int64.add n (volume box)) 0L pieces

exception Exhausted

let analyze ~dims ~patterns ~budget =
  match universe dims with
  | None -> Invalid
  | Some full when budget < 0 || List.length patterns > 256 ||
      not (List.for_all (valid_row full) patterns) -> Invalid
  | Some full ->
      let work = ref 0 in
      let spend () =
        if !work >= budget then raise Exhausted;
        incr work
      in
      let analyze_row residual pattern =
        let owned, remaining = List.fold_left (fun (owned, remaining) box ->
          spend ();
          match intersection box pattern with
          | None -> (owned, box :: remaining)
          | Some hit ->
              let pieces = subtract box pattern in
              List.iter (fun _ -> spend ()) pieces;
              (hit :: owned, List.rev_append pieces remaining))
            ([], []) residual in
        if List.length remaining > 4096 || List.length owned > 4096 then
          raise Exhausted;
        let owned = List.rev owned in
        ({ owned = total owned; witness = witness owned; pieces = owned },
         List.rev remaining)
      in
      try
        let rows, residual = List.fold_left (fun (rows, residual) pattern ->
          let row, remaining = analyze_row residual pattern in
          (row :: rows, remaining)) ([], [full]) patterns in
        Complete {
          rows = List.rev rows;
          uncovered = residual;
          uncovered_count = total residual;
          uncovered_witness = witness residual;
          work = !work;
        }
      with Exhausted -> Unknown !work


type verification = Verified of int | Rejected of string | Inconclusive of int

exception Rejection of string

(* Detached symbolic certificate checker. This deliberately does not call
   analyze, subtract, intersection, volume, or witness. Disjointness and
   exact total volume imply that no categorical product point is omitted. *)
let verify ~dims ~patterns ~report ~budget =
  let work = ref 0 in
  let spend () =
    if !work >= budget then raise Exhausted;
    incr work
  in
  let reject why = raise (Rejection why) in
  let ensure condition why = if not condition then reject why in
  let full = match universe dims with Some x -> x | None -> [] in
  let valid piece =
    List.length piece = List.length full &&
    List.for_all2 (fun mask cap -> mask > 0 && mask land cap = mask) piece full
  in
  let disjoint a b =
    List.exists2 (fun x y -> x land y = 0) a b
  in
  let subset a b =
    List.for_all2 (fun x y -> x land y = x) a b
  in
  let exact_size box =
    List.fold_left (fun n mask ->
      let cardinality = List.length (List.filter
        (fun bit -> mask land (1 lsl bit) <> 0) (List.init 8 Fun.id)) in
      Int64.mul n (Int64.of_int cardinality)) 1L box
  in
  let exact_group pieces =
    List.fold_left (fun n box -> Int64.add n (exact_size box)) 0L pieces
  in
  let exact_first pieces =
    let points = List.map (List.map (fun mask ->
      List.find (fun bit -> mask land (1 lsl bit) <> 0) (List.init 8 Fun.id))) pieces in
    match List.sort compare points with [] -> None | p :: _ -> Some p
  in
  try
    ensure (full <> [] && budget >= 0 && List.length patterns <= 256)
      "invalid universe or budget";
    ensure (List.for_all (valid_row full) patterns) "invalid pattern";
    ensure (List.length report.rows = List.length patterns) "row count mismatch";
    let all_pieces = ref [] in
    let earlier = ref [] in
    let add piece =
      spend ();
      ensure (valid piece) "invalid piece";
      List.iter (fun prior ->
        spend ();
        ensure (disjoint piece prior) "overlapping certificate pieces") !all_pieces;
      all_pieces := piece :: !all_pieces
    in
    let check_group pieces count first =
      ensure (exact_group pieces = count) "incorrect ownership count";
      ensure (exact_first pieces = first) "incorrect first witness"
    in
    let piece_count = List.fold_left (fun n row -> n + List.length row.pieces)
      (List.length report.uncovered) report.rows in
    if piece_count > 8192 then raise Exhausted;
    List.iter2 (fun pattern row ->
      List.iter (fun p ->
        add p;
        spend ();
        ensure (subset p pattern) "piece outside claimed owner";
        List.iter (fun prior ->
          spend ();
          ensure (disjoint p prior) "piece matches earlier row") !earlier)
        row.pieces;
      check_group row.pieces row.owned row.witness;
      earlier := pattern :: !earlier) patterns report.rows;
    List.iter (fun p ->
      add p;
      List.iter (fun pattern ->
        spend ();
        ensure (disjoint p pattern) "uncovered piece matches a row") patterns)
      report.uncovered;
    check_group report.uncovered report.uncovered_count report.uncovered_witness;
    ensure (exact_group !all_pieces = exact_size full) "incomplete product partition";
    Verified !work
  with
  | Rejection why -> Rejected why
  | Exhausted -> Inconclusive !work


type optimization =
  | Compacted of { report : report; before : int; after : int; optimization_work : int }
  | Compact_unknown of int
  | Compact_rejected of string

(* Coalesce two disjoint pieces only when all coordinates but one agree.
   Their union is then itself a Cartesian box. Use lexical pair selection
   to make the result deterministic; this is a fixed point, not a claim
   of globally minimum rectangle cover. *)
let coalesce ~dims ~patterns ~report ~budget =
  match verify ~dims ~patterns ~report ~budget with
  | Rejected why -> Compact_rejected why
  | Inconclusive n -> Compact_unknown n
  | Verified initial ->
      let work = ref initial in
      let spend () =
        if !work >= budget then raise Exhausted;
        incr work
      in
      let combine a b =
        let rec walk changed a b =
          match a,b with
          | [],[] -> if changed then Some [] else None
          | x::xs,y::ys when x = y ->
              Option.map (fun tail -> x::tail) (walk changed xs ys)
          | x::xs,y::ys when not changed && x land y = 0 ->
              Option.map (fun tail -> (x lor y)::tail) (walk true xs ys)
          | _ -> None
        in
        walk false a b
      in
      let rec take_pair prefix = function
        | [] -> None
        | a::tail ->
            let rec find between = function
              | [] -> take_pair (a::prefix) tail
              | b::rest ->
                  spend ();
                  match combine a b with
                  | Some merged ->
                      Some (merged :: List.rev_append prefix
                        (List.rev_append between rest))
                  | None -> find (b::between) rest
            in
            find [] tail
      in
      let rec fixed pieces =
        let pieces = List.sort compare pieces in
        match take_pair [] pieces with
        | None -> pieces
        | Some merged -> fixed merged
      in
      let number r = List.fold_left (fun n row -> n + List.length row.pieces)
        (List.length r.uncovered) r.rows in
      try
        let updated = {report with
          rows = List.map (fun row -> {row with pieces = fixed row.pieces}) report.rows;
          uncovered = fixed report.uncovered} in
        match verify ~dims ~patterns ~report:updated ~budget:(budget - !work) with
        | Verified n -> Compacted {
            report = updated; before = number report; after = number updated;
            optimization_work = !work + n }
        | Inconclusive n -> Compact_unknown (!work + n)
        | Rejected why -> Compact_rejected why
      with Exhausted -> Compact_unknown !work


(** Deterministic detached mathematical certificates. *)
type envelope = { dims : int list; patterns : box list; report : report }

let max_envelope_bytes = 100000
exception Bad_encoding

let encode_envelope e =
  match universe e.dims with
  | None -> None
  | Some full ->
      let valid_piece piece =
        valid_row full piece && List.for_all (fun mask -> mask > 0) piece in
      let valid_point = function
        | None -> true
        | Some p -> List.length p = List.length e.dims &&
                    List.for_all2 (fun v d -> v >= 0 && v < d) p e.dims in
      let groups = List.map (fun row -> row.pieces, row.owned, row.witness) e.report.rows @
                   [e.report.uncovered, e.report.uncovered_count, e.report.uncovered_witness] in
      let valid_group (pieces,count,point) =
        List.length pieces <= 4096 && List.for_all valid_piece pieces &&
        count >= 0L && count <= volume full && valid_point point in
      let pieces = List.fold_left (fun n (p,_,_) -> n + List.length p) 0 groups in
      if List.length e.patterns > 256 || List.length e.patterns <> List.length e.report.rows ||
         not (List.for_all (valid_row full) e.patterns) ||
         not (List.for_all valid_group groups) || pieces > 8192 || e.report.work < 0
      then None else
        let b = Buffer.create 256 in
        let u8 n = Buffer.add_char b (Char.chr n) in
        let u16 n = u8 (n land 255); u8 (n lsr 8) in
        let u64 n =
          for i = 0 to 7 do
            u8 (Int64.to_int (Int64.logand 255L (Int64.shift_right_logical n (8*i))))
          done in
        let masks = List.iter u8 in
        let group (boxes,count,point) =
          u16 (List.length boxes);
          List.iter masks (List.sort compare boxes);
          u64 count;
          match point with None -> u8 0 | Some p -> u8 1; masks p in
        Buffer.add_string b "GCP1";
        u8 (List.length e.dims);
        masks e.dims;
        u16 (List.length e.patterns);
        List.iter masks e.patterns;
        List.iter group groups;
        u64 (Int64.of_int e.report.work);
        let data = Buffer.to_bytes b in
        if Bytes.length data > max_envelope_bytes then None else Some data

let decode_envelope data =
  if Bytes.length data < 5 || Bytes.length data > max_envelope_bytes then None
  else
    let pos = ref 0 in
    let u8 () =
      if !pos >= Bytes.length data then raise Bad_encoding;
      let x = Char.code (Bytes.get data !pos) in incr pos; x in
    let u16 () = let lo = u8 () in let hi = u8 () in lo lor (hi lsl 8) in
    let u64 () =
      let value = ref 0L in
      for i = 0 to 7 do
        let x = u8 () in
        value := Int64.logor !value (Int64.shift_left (Int64.of_int x) (8*i))
      done;
      !value in
    try
      if Bytes.sub_string data 0 4 <> "GCP1" then raise Bad_encoding;
      pos := 4;
      let dimensions = u8 () in
      if dimensions < 1 || dimensions > 8 then raise Bad_encoding;
      let masks () = List.init dimensions (fun _ -> u8 ()) in
      let dims = masks () in
      let n = u16 () in
      if n > 256 then raise Bad_encoding;
      let patterns = List.init n (fun _ -> masks ()) in
      let seen = ref 0 in
      let group () =
        let count = u16 () in
        seen := !seen + count;
        if count > 4096 || !seen > 8192 then raise Bad_encoding;
        let pieces = List.init count (fun _ -> masks ()) in
        let owned = u64 () in
        let witness = match u8 () with
          | 0 -> None | 1 -> Some (masks ()) | _ -> raise Bad_encoding in
        (pieces,owned,witness) in
      let rows = List.init n (fun _ ->
        let pieces,owned,witness = group () in {pieces;owned;witness}) in
      let uncovered,uncovered_count,uncovered_witness = group () in
      let work = u64 () in
      if work < 0L || work > Int64.of_int max_int || !pos <> Bytes.length data
      then raise Bad_encoding;
      let report = {rows;uncovered;uncovered_count;uncovered_witness;work=Int64.to_int work} in
      let e = {dims;patterns;report} in
      match encode_envelope e with
      | Some canonical when Bytes.equal canonical data -> Some e
      | _ -> None
    with Bad_encoding -> None

let replay_envelope data ~budget =
  match decode_envelope data with
  | None -> Rejected "invalid canonical GCP1 envelope"
  | Some e -> verify ~dims:e.dims ~patterns:e.patterns ~report:e.report ~budget
