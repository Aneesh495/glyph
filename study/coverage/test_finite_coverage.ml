open Finite_coverage

let satisfies pattern point =
  List.for_all2 (fun mask symbol -> mask land (1 lsl symbol) <> 0)
    pattern point

let rec points = function
  | [] -> [[]]
  | d :: rest ->
      List.concat_map (fun v -> List.map (fun tail -> v :: tail) (points rest))
        (List.init d Fun.id)

let first = function [] -> None | x :: _ -> Some x

let check dims patterns =
  let all = points dims in
  let rec oracle remaining rows =
    match rows with
    | [] -> ([], remaining)
    | p :: rest ->
        let owned, left = List.partition (satisfies p) remaining in
        let tail, residual = oracle left rest in
        (owned :: tail, residual)
  in
  let expected, remainder = oracle all patterns in
  match analyze ~dims ~patterns ~budget:10000 with
  | Complete report ->
      assert (List.length report.rows = List.length expected);
      List.iter2 (fun row points ->
        assert (row.owned = Int64.of_int (List.length points));
        assert (row.witness = first points);
        List.iter (fun p ->
          let n = List.length (List.filter (fun b -> satisfies b p) row.pieces) in
          assert (n = if List.mem p points then 1 else 0)) all)
        report.rows expected;
      assert (report.uncovered_count = Int64.of_int (List.length remainder));
      assert (report.uncovered_witness = first remainder);
      List.iter (fun p ->
        let n = List.length (List.filter (fun b -> satisfies b p) report.uncovered) in
        assert (n = if List.mem p remainder then 1 else 0)) all;
      if report.work > 0 then
        assert (match analyze ~dims ~patterns ~budget:(report.work - 1)
          with Unknown _ -> true | _ -> false)
  | _ -> failwith "unexpected incomplete mathematical result"

let () =
  let patterns = List.concat_map (fun a ->
    List.init 8 (fun b -> [a;b])) (List.init 4 Fun.id) in
  let cases = ref 0 in
  List.iter (fun a -> List.iter (fun b -> List.iter (fun c ->
    check [2;3] [a;b;c]; incr cases) patterns) patterns) patterns;
  assert (!cases = 32768);
  Printf.printf "matched %d ordered matrices and %d direct tuples\n" !cases (!cases * 6);
  check [2;2;2] [[1;3;3]; [3;1;3]; [3;3;1]];
  let large = analyze ~dims:[8;8;8;8;8;8;8;8] ~patterns:[] ~budget:0 in
  assert (match large with Complete r -> r.uncovered_count = 16777216L | _ -> false);
  assert (analyze ~dims:[2] ~patterns:[[4]] ~budget:10 = Invalid);
  assert (analyze ~dims:[0] ~patterns:[] ~budget:10 = Invalid);
  assert (analyze ~dims:[2] ~patterns:[[1]] ~budget:0 = Unknown 0)


let produced dims patterns =
  match analyze ~dims ~patterns ~budget:10000 with
  | Complete r -> r | _ -> failwith "missing mathematical report"

let rejected = function Rejected _ -> true | _ -> false

let () =
  let dims = [2;3] in
  let patterns = List.concat_map (fun a ->
    List.init 8 (fun b -> [a;b])) (List.init 4 Fun.id) in
  let cases = ref 0 in
  List.iter (fun a -> List.iter (fun b ->
    let rows = [a;b] in
    let report = produced dims rows in
    begin match verify ~dims ~patterns:rows ~report ~budget:100000 with
    | Verified n when n > 0 ->
        assert (match verify ~dims ~patterns:rows ~report ~budget:(n-1)
          with Inconclusive _ -> true | _ -> false)
    | Verified _ -> ()
    | _ -> failwith "independent verifier rejected valid result"
    end;
    let forged = { report with uncovered_count = Int64.succ report.uncovered_count } in
    assert (rejected (verify ~dims ~patterns:rows ~report:forged ~budget:100000));
    incr cases) patterns) patterns;
  assert (!cases = 1024);
  let rows = [[1;7]; [3;7]] in
  let report = produced dims rows in
  let certify report = verify ~dims ~patterns:rows ~report ~budget:100000 in
  begin match report.rows with
  | r :: s :: [] ->
      assert (rejected (certify {report with rows = [{r with owned = 0L};s]}));
      assert (rejected (certify {report with rows = [{r with witness = Some [1;0]};s]}));
      assert (rejected (certify {report with rows = [{r with pieces = r.pieces @ r.pieces};s]}));
      assert (rejected (certify {report with rows = [{owned = 0L; witness = None; pieces = []};s]}));
      assert (rejected (certify {report with rows = [s;r]}))
  | _ -> failwith "wrong report rows"
  end;
  assert (rejected (verify ~dims:[3;3] ~patterns:rows ~report ~budget:100000));
  Printf.printf "verified %d detached reports and rejected explicit false claims\n" !cases


let () =
  let dims = [2;3] in
  let patterns = List.concat_map (fun a ->
    List.init 8 (fun b -> [a;b])) (List.init 4 Fun.id) in
  let changed = ref 0 in
  let cases = ref 0 in
  List.iter (fun a -> List.iter (fun b -> List.iter (fun c ->
    let rows = [a;b;c] in
    let report = produced dims rows in
    match coalesce ~dims ~patterns:rows ~report ~budget:100000 with
    | Compacted optimized ->
        assert (optimized.after <= optimized.before);
        if optimized.after < optimized.before then incr changed;
        assert (match coalesce ~dims ~patterns:rows ~report:optimized.report ~budget:100000 with
          Compacted again -> again.report = optimized.report
          | _ -> false);
        List.iter (fun point ->
          List.iter2 (fun original revised ->
            assert (List.exists (fun b -> satisfies b point) original.pieces =
              List.exists (fun b -> satisfies b point) revised.pieces))
            report.rows optimized.report.rows;
          assert (List.exists (fun b -> satisfies b point) report.uncovered =
            List.exists (fun b -> satisfies b point) optimized.report.uncovered))
          (points dims);
        assert (match coalesce ~dims ~patterns:rows ~report ~budget:(optimized.optimization_work-1) with
          Compact_unknown _ -> true | _ -> false);
        incr cases
    | _ -> failwith "unexpected compaction result") patterns) patterns) patterns;
  assert (!cases = 32768 && !changed = 3456);
  Printf.printf "coalesced %d matrices, reduced piece count in %d\n" !cases !changed


let bytes_of e = match encode_envelope e with
  | Some bytes -> bytes | None -> failwith "invalid test envelope"

let () =
  let dims = [2;3] in
  let patterns = List.concat_map (fun a ->
    List.init 8 (fun b -> [a;b])) (List.init 4 Fun.id) in
  let cases = ref 0 in
  List.iter (fun a -> List.iter (fun b ->
    let rows = [a;b] in
    let report = produced dims rows in
    let bytes = bytes_of {dims;patterns=rows;report} in
    let decoded = match decode_envelope bytes with
      | Some e -> e | None -> failwith "valid envelope rejected" in
    assert (Bytes.equal bytes (bytes_of decoded));
    assert (match replay_envelope bytes ~budget:100000 with Verified _ -> true | _ -> false);
    assert (match replay_envelope bytes ~budget:0 with Inconclusive _ -> true | _ -> false);
    incr cases) patterns) patterns;
  assert (!cases = 1024);
  let rows = [[1;7]; [3;7]] in
  let report = produced dims rows in
  let bytes = bytes_of {dims;patterns=rows;report} in
  for i = 0 to Bytes.length bytes - 1 do
    assert (decode_envelope (Bytes.sub bytes 0 i) = None)
  done;
  assert (decode_envelope (Bytes.cat bytes (Bytes.of_string "x")) = None);
  let invalid = Bytes.copy bytes in
  Bytes.set invalid 0 'X';
  assert (decode_envelope invalid = None);
  let forged = {report with uncovered_count = Int64.succ report.uncovered_count} in
  assert (rejected (replay_envelope (bytes_of {dims;patterns=rows;report=forged}) ~budget:100000));
  assert (rejected (replay_envelope (bytes_of {dims;patterns=[[2;7];[3;7]];report}) ~budget:100000));
  Printf.printf "round-tripped and independently replayed %d canonical envelopes\n" !cases


let int64_power base exponent =
  let rec loop acc n =
    if n = 0 then acc else loop (Int64.mul acc base) (n-1)
  in loop 1L exponent

let () =
  let dims = List.init 8 (fun _ -> 8) in
  let patterns = List.init 8 (fun i ->
    List.init 8 (fun j -> if i = j then 1 else 255)) in
  let report = produced dims patterns in
  List.iteri (fun i row ->
    assert (row.owned = Int64.mul (int64_power 7L i) (int64_power 8L (7-i))))
    report.rows;
  assert (report.uncovered_count = int64_power 7L 8);
  let represented = List.fold_left (fun n row -> Int64.add n row.owned)
    report.uncovered_count report.rows in
  assert (represented = 16777216L);
  let bytes = bytes_of {dims;patterns;report} in
  assert (match replay_envelope bytes ~budget:100000 with Verified _ -> true | _ -> false);
  let dense_dims = [4;4;4;4;4] in
  let overlapping = List.init 12 (fun i ->
    List.init 5 (fun j -> 1 + ((i * 5 + j * 3 + i * j * 2 + i * i) mod 15))) in
  check dense_dims overlapping;
  let dense = produced dense_dims overlapping in
  assert (match coalesce ~dims:dense_dims ~patterns:overlapping ~report:dense ~budget:100000 with
    Compacted r -> r.after <= r.before | _ -> false);
  Printf.printf "scaling control: 16777216 abstract tuples, 8 first-match rows, exact count and verified replay\n"
