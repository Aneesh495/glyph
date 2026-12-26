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
