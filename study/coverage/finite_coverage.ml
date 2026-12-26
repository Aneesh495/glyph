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
