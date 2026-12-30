(** Bounded finite coverage of actual typechecked Glyph match sites.
    Reports unconditional structural coverage only: a guard may still fail.
    No new unification; opaque, recursive or oversized domains abstain. *)

type value =
  | Unit
  | Bool of bool
  | Tuple of value list
  | Constructor of Ident.t * value list

type row_summary = {
  arm_span : Span.t;
  guarded : bool;
  possible_new_values : int;
  first_possible : value option;
}

type report =
  | Unknown of string
  | Complete of { domain_size : int; rows : row_summary list;
                  unconditionally_uncovered : int; first_uncovered : value option }

exception Unsupported of string

type shape =
  | SUnit
  | SBool
  | STuple of shape list
  | SVariant of (Ident.t * shape list) list

let rec substitute bindings ty =
  match Ty.repr ty with
  | Ty.TVar { contents = (Ty.Generic tv | Ty.Unbound tv) } ->
      Option.value (List.assoc_opt tv.Ty.id bindings) ~default:ty
  | Ty.TApp (a,b) -> Ty.TApp (substitute bindings a, substitute bindings b)
  | Ty.TTuple xs -> Ty.TTuple (List.map (substitute bindings) xs)
  | other -> other

let type_application t =
  let rec go args t =
    match Ty.repr t with
    | Ty.TApp (head,arg) -> go (arg::args) head
    | Ty.TCon name -> Some (name,args)
    | _ -> None
  in
  go [] t

let shape_of_type env ty =
  let nodes = ref 0 in
  let rec go ancestors depth ty =
    incr nodes;
    if depth > 32 || !nodes > 8192 then raise (Unsupported "type shape exceeds expansion limit");
    let descend = go ancestors (depth+1) in
    match Ty.repr ty with
    | Ty.TUnit -> SUnit
    | Ty.TBool -> SBool
    | Ty.TTuple fields -> STuple (List.map descend fields)
    | other ->
        (match type_application other with
        | None -> raise (Unsupported "opaque or unbounded scrutinee type")
        | Some (name,args) ->
            if List.mem name ancestors then raise (Unsupported "recursive scrutinee type");
            match Env.find_type env (Ident.of_string name) with
            | Some { Env.kind = Env.Variant constructors; _ } ->
                if List.length constructors > 8192 then
                  raise (Unsupported "variant exceeds expansion limit");
                let shape_ctor (ctor : Env.constructor_info) =
                  let Ty.Forall (qs, scheme_body) = ctor.scheme in
                  if List.length qs <> List.length args then
                    raise (Unsupported "unresolved type arguments");
                  let bindings = List.map2 (fun q a -> (q.Ty.id,a)) qs args in
                  let fields,_ = Ty.peel_arrows scheme_body in
                  if List.length fields <> ctor.arity then
                    raise (Unsupported "invalid constructor arity");
                  (ctor.name, List.map (fun t -> go (name::ancestors) (depth+1)
                                           (substitute bindings t)) fields)
                in
                SVariant (List.map shape_ctor constructors)
            | _ -> raise (Unsupported "abstract or unknown type"))
  in
  go [] 0 ty

let cardinality ~budget shape =
  let checked_sum a b =
    if b > budget - a then raise (Unsupported "finite domain exceeds budget");
    a+b in
  let checked_product a b =
    if b <> 0 && a > budget / b then raise (Unsupported "finite domain exceeds budget");
    a*b in
  let rec count = function
    | SUnit -> 1
    | SBool -> if budget < 2 then raise (Unsupported "finite domain exceeds budget") else 2
    | STuple xs -> List.fold_left (fun a x -> checked_product a (count x)) 1 xs
    | SVariant ctors ->
        List.fold_left (fun a (_,xs) -> checked_sum a (count (STuple xs))) 0 ctors
  in
  let size = count shape in
  if size > budget then raise (Unsupported "finite domain exceeds budget");
  size

let rec enumerate = function
  | SUnit -> [Unit]
  | SBool -> [Bool false; Bool true]
  | STuple xs -> List.map (fun fields -> Tuple fields) (product xs)
  | SVariant ctors -> List.concat_map (fun (ctor,xs) ->
      List.map (fun fields -> Constructor (ctor,fields)) (product xs)) ctors
and product = function
  | [] -> [[]]
  | x::xs ->
      let values = enumerate x in
      if values = [] then []
      else
        let tails = product xs in
        List.concat_map (fun value -> List.map (fun tail -> value::tail) tails) values

let rec matches (p : Ast.pat) value =
  match p.pat_desc, value with
  | (Ast.Pat_wild | Ast.Pat_var _), _ -> true
  | Ast.Pat_lit Ast.Lit_unit, Unit -> true
  | Ast.Pat_lit (Ast.Lit_bool a), Bool b -> a=b
  | Ast.Pat_ctor (a,ps), Constructor (b,vs) ->
      Ident.equal a b && List.length ps = List.length vs && List.for_all2 matches ps vs
  | Ast.Pat_tuple ps, Tuple vs ->
      List.length ps = List.length vs && List.for_all2 matches ps vs
  | Ast.Pat_or (a,b), v -> matches a v || matches b v
  | (Ast.Pat_as (inner,_) | Ast.Pat_annotate (inner,_)), v -> matches inner v
  | _ -> false

let pattern_work cases =
  let nodes = ref 0 in
  let rec visit depth (p : Ast.pat) =
    incr nodes;
    if depth > 64 || !nodes > 1_000_000 then
      raise (Unsupported "pattern shape exceeds expansion limit");
    let child = visit (depth+1) in
    match p.pat_desc with
    | Ast.Pat_ctor (_, xs) | Ast.Pat_tuple xs -> List.iter child xs
    | Ast.Pat_or (a,b) -> child a; child b
    | Ast.Pat_as (inner,_) | Ast.Pat_annotate (inner,_) -> child inner
    | Ast.Pat_wild | Ast.Pat_var _ | Ast.Pat_lit _ -> ()
  in
  List.iter (fun (c : Ast.case) -> visit 0 c.case_pat) cases;
  !nodes

let analyze_with_match_checks ?(budget=4096) (site : Infer.match_site) =
  if budget < 1 || budget > 65536 then invalid_arg "coverage budget must be 1..65536";
  let checks = ref 0 in
  let report = try
    let shape = shape_of_type site.match_env site.scrutinee_type in
    let domain_size = cardinality ~budget shape in
    let work = pattern_work site.match_cases in
    if domain_size <> 0 && work > 1_000_000 / domain_size then
      raise (Unsupported "pattern/domain work exceeds cap");
    let remaining = ref (enumerate shape) in
    let rows = List.map (fun (case : Ast.case) ->
      let guarded = Option.is_some case.case_guard in
      let matched v = incr checks; matches case.case_pat v in
      (* An unconditional row partitions the current domain in one pass.
         Guarded rows only report possible values and do not remove them.
         Both operations preserve canonical witness order. *)
      let possible =
        if guarded then List.filter matched !remaining
        else
          let yes,no = List.partition matched !remaining in
          remaining := no;
          yes
      in
      { arm_span=case.case_span; guarded; possible_new_values=List.length possible;
        first_possible=List.nth_opt possible 0 }) site.match_cases in
    Complete { domain_size; rows; unconditionally_uncovered=List.length !remaining;
               first_uncovered=List.nth_opt !remaining 0 }
  with Unsupported reason -> Unknown reason in
  (report, !checks)

let analyze ?(budget=4096) site = fst (analyze_with_match_checks ~budget site)

let rec render_value = function
  | Unit -> "()"
  | Bool b -> string_of_bool b
  | Tuple xs -> "(" ^ String.concat ", " (List.map render_value xs) ^ ")"
  | Constructor (name,[]) -> Ident.name name
  | Constructor (name,xs) -> Ident.name name ^ "(" ^
      String.concat ", " (List.map render_value xs) ^ ")"
