(*
This transformation
 1) reorders premises and
 2) explicitly denote a premise if it is an assignment.
by performing dataflow analysis.
*)

open Util
open Source
open Il.Ast
open Free


(* Helpers *)

let rec list_count' pred acc = function
| [] -> acc
| hd :: tl -> list_count' pred (acc + if pred hd then 1 else 0) tl
let list_count pred = list_count' pred 0

let not_ f x = not (f x)

let (--) xs ys = List.filter (fun x -> not (List.mem x ys)) xs

let get_or_else v = function
| Some v -> v
| None -> v

(* Helper for handling free-var set *)
let subset x y = Set.subset x.varid y.varid

type tag =
  | Condition
  | Assign of string list
(* type row = tag * prem * int list *)
let unwrap (_, p, _) = p
let targets (t, _, _) = match t with Assign targets -> targets | _ -> assert false

(* are all free variables in the premise known? *)
let is_tight env (tag, prem, _) =
  match tag with
  | Condition -> subset (free_prem false prem) env
  | _ -> false

(* are all free variables except to-be-assigned known? *)
let is_assign env (tag, prem, _) =
  match tag with
  | Assign frees -> subset (diff (free_prem false prem) {empty with varid = (Set.of_list frees)}) env
  | _ -> false

(* Rewrite iterexp of IterPr *)
let rewrite (iter, xes) e =
  let rewrite' e' =
    match e' with
    | VarE x ->
      List.find_map (fun (x', el) ->
        if Il.Eq.eq_id x x' then Some (IterE (e, (iter, [x', el]))) else None
      ) xes
      |> get_or_else e'
    | _ -> e'
  in
  Source.map rewrite' e
let rewrite_id (_, xes) id =
  List.find_map (fun (x, el) ->
    match el.it with
    | VarE id' when id = x.it -> Some id'.it
    | _ -> None
  ) xes
  |> get_or_else id
let rec rewrite_iterexp' iterexp pr =
  let transformer =
    { Il_walk.base_transformer with transform_exp = rewrite iterexp } in
  let new_ = Il_walk.transform_exp transformer in
  match pr with
  | RulePr (id, args, mixop, e) -> RulePr (id, args, mixop, new_ e)
  | IfPr e -> IfPr (new_ e)
  | LetPr (e1, e2, ids) ->
    let new_ids = List.map (rewrite_id iterexp) ids in
    LetPr (new_ e1, new_ e2, new_ids)
  | ElsePr -> ElsePr
  | IterPr (pr, (iter, xes)) -> IterPr (rewrite_iterexp iterexp pr, (iter, xes |> List.map (fun (x, e) -> (x, new_ e))))
  | NegPr pr' -> NegPr (rewrite_iterexp iterexp pr')
and rewrite_iterexp iterexp pr = Source.map (rewrite_iterexp' iterexp) pr

(* Recover iterexp of IterPr *)
let recover (iter, xes) e =
  match e.it with
  | IterE ({it = VarE x; _} as inner_e, (iter', [x', el])) when Il.Eq.(eq_id x x' && eq_iter iter iter') ->
    List.find_map (fun (x', el') ->
      if Il.Eq.(eq_id x x' && eq_exp el el') then Some inner_e else None
    ) xes
    |> get_or_else e
  | _ -> e
let recover_id (_, xes) id =
  List.find_map (fun (x, el) ->
    match el.it with
    | VarE id' when id = id'.it -> Some x.it
    | _ -> None
  ) xes
  |> get_or_else id
let rec recover_iterexp' iterexp pr =
  let transformer =
    { Il_walk.base_transformer with transform_exp = recover iterexp } in
  let new_ = Il_walk.transform_exp transformer in
  match pr with
  | RulePr (id, args, mixop, e) -> RulePr (id, args, mixop, new_ e)
  | IfPr e -> IfPr (new_ e)
  | LetPr (e1, e2, ids) ->
    let new_ids = List.map (recover_id iterexp) ids in
    LetPr (new_ e1, new_ e2, new_ids)
  | ElsePr -> ElsePr
  | IterPr (pr, (iter, xes)) -> IterPr (recover_iterexp iterexp pr, (iter, xes |> List.map (fun (x, e) -> (x, new_ e))))
  | NegPr prem -> NegPr (recover_iterexp iterexp prem)
and recover_iterexp iterexp pr = Source.map (recover_iterexp' iterexp) pr

(* is this assign premise a if-let? *)
let is_cond_assign prem =
  match prem.it with
  | LetPr ({it = CaseE (_, _); _}, _, _) -> true
  | _ -> false

(* is this assign premise encoded premise for popping one value? *)
let is_pop env row =
  is_assign env row &&
  match (unwrap row).it with
  | LetPr (_, {it = CallE (_, {it = ExpA n; _} :: _); note; _}, _) when Il.Print.string_of_typ note = "stackT" ->
    (match n.it with
    | NumE (`Nat i) -> Z.equal i (Z.one)
    | _ -> false)
  | _ -> false

(* Conditions that become ready together keep the order of their premises *)
let by_premise_order rows =
  let index (_, _, coverings) = List.hd coverings in
  List.stable_sort (fun r1 r2 -> compare (index r1) (index r2)) rows

(* Assignments that become ready together keep the order in which the spec writes them:
   the premises in order, and the operands of the instruction from left to right *)
let by_source_order rows =
  let pos (_, prem, coverings) = (prem.at.left.line, prem.at.left.column, List.hd coverings) in
  List.stable_sort (fun r1 r2 -> compare (pos r1) (pos r2)) rows

(* iteratively select pop, condition and assignment premises,
 * effectively sorting the premises as a result. *)
let rec select_pops prems acc env fb =
  match prems with
  | [] -> Some acc
  | _ ->
    let (pops, non_pops) = List.partition (is_pop env) prems in
    match pops with
    | [] ->
      select_tight prems acc env fb
    | _ ->
      let pops' = List.map unwrap pops in
      let new_env = pops
        |> List.map targets
        |> List.concat
        |> List.fold_left (fun env x ->
          union env { empty with varid = Set.singleton x }
        ) env
      in
      select_pops non_pops (acc @ pops') new_env fb

and select_tight prems acc env fb =
  match prems with
  | [] -> Some acc
  | _ ->
    let (tights, non_tights) = List.partition (is_tight env) prems in
    select_assign non_tights (acc @ List.map unwrap (by_premise_order tights)) env fb

and select_assign prems acc env fb =
  match prems with
  | [] -> Some acc
  | _ ->
    let (pops, non_pops) = List.partition (is_pop env) prems in
    let (assigns, non_assigns) =
      if pops = [] then
        List.partition (is_assign env) prems
      else
        pops, non_pops
    in
    match assigns with
    | [] ->
      let len = List.length acc in
      if len > fst !fb then
        fb := (len, acc @ List.map unwrap non_assigns);
      None
    | _ ->
      let cond_assigns, non_cond_assigns =
        List.map unwrap (by_source_order assigns)
        |> List.partition is_cond_assign
      in
      let assigns' = cond_assigns @ non_cond_assigns in
      let new_env = assigns
        |> List.map targets
        |> List.concat
        |> List.fold_left (fun env x ->
          union env { empty with varid = Set.singleton x }
        ) env
      in
      select_pops non_assigns (acc @ assigns') new_env fb

let select_target_col rows cols =
  let count col = list_count (fun (_, _, coverings) -> List.exists ((=) col) coverings) rows in
  List.fold_left (fun (cand, cnt) c ->
    let cnt' = count c in
    if cnt' < cnt then (c, cnt') else (cand, cnt)
  ) (-1, List.length rows + 1) cols |> fst

let covers (_, _, coverings) col = List.exists ((=) col) coverings
let disjoint_row (_, _, coverings1) (_, _, coverings2) = List.for_all (fun c -> List.for_all ((<>) c) coverings1) coverings2

(* Saves best attempt of knuth, to recover from knuth failure.
 * Can be removed when knuth is guaranteeded to be succeed. *)
let best = ref (0, [])

let rec knuth rows cols selected_rows = match cols with
  | [] -> [ selected_rows ]
  | _ ->
    if fst !best > List.length cols then (
      let is_condition (tag, _, _) = match tag with | Condition -> true | _ -> false in
      best:= (List.length cols, selected_rows @ List.filter is_condition rows) );
    let target_col = select_target_col rows cols in
    List.concat_map (fun r ->
      if not (covers r target_col) then [] else
        let new_rows = List.filter (disjoint_row r) rows in
        let new_cols = List.filter (not_ (covers r)) cols in
        knuth new_rows new_cols (r :: selected_rows)
    ) rows

let rec index_of acc xs x = match xs with
  | [] -> None
  | h :: t -> if h = x then Some acc else index_of (acc + 1) t x

let free_exp_list e = (free_exp false e).varid |> Set.elements
let free_arg_list e = (free_arg false e).varid |> Set.elements

let rec powset = function
| [] -> [ [] ]
| hd :: tl -> List.concat_map (fun pow -> [ hd :: pow ; pow ]) (powset tl)

let wrap x = [x]

let singletons = List.map wrap

let group_arg e _ =
  match e.it with
  | CallE (_, args) -> List.map free_arg_list args
  | _ -> assert false

let large_enough_subsets xs =
  let yss = powset xs in
  let n = List.length xs in
  (* Assumption: Allowing one variable to be known *)
  (* TODO: Increase this limit by reducing execution time *)
  let min = if n >= 2 then n-1 else n in
  List.filter ( fun ys -> min <= List.length ys ) yss

let (@@@) f g x = f x @ g x

let is_not_lhs e = match e.it with
| LenE _ | IterE (_, (ListN (_, Some _), _)) | DotE _ -> true
| _ -> false

(* Hack to handle RETURN_CALL_ADDR, eventually should be removed *)
let is_atomic_lhs e = match e.it with
| CaseE (op, { it = CaseE (Xl.Mixop.(Infix (Arg (), {it = Arrow; _}, Arg ())), { it = TupE [ { it = IterE (_, (ListN _, _)); _} ; { it = IterE (_, (ListN _, _)); _} ] ; _} ); _ }) ->
  Il2al_util.case_head op = "FUNC"
| _ -> false

(* Hack to handle ARRAY.INIT_DATA, eventually should be removed *)
let is_call e = match e.it with
| CallE _ -> true
| _ -> false

let subset_selector e =
  if is_not_lhs e then (fun _ -> [])
  else if is_call e then singletons @@@ group_arg e
  else if is_atomic_lhs e then wrap
  else large_enough_subsets

let rows_of_eq vars len i l r at =
  (free_exp_list l -- free_exp_list r)
  |> subset_selector l
  |> List.filter_map (fun frees ->
    let covering_vars = List.filter_map (index_of len vars) frees in
    if List.length frees = List.length covering_vars then (
      Some (Assign frees, LetPr (l, r, frees) $ at, [i] @ covering_vars) )
    else
      None
  )

let rec rows_of_prem vars len i p =
  match p.it with
  | IfPr e ->
    (match e.it with
      | CmpE (`EqOp, _, l, r) ->
        [ Condition, p, [i] ]
        @ rows_of_eq vars len i l r p.at
        @ rows_of_eq vars len i r l p.at
      | MemE (l, r) ->
        [ Condition, p, [i] ]
        @ rows_of_eq vars len i l { r with it = TheE r } p.at
      | _ -> [ Condition, p, [i] ]
    )
  | LetPr (_, _, targets) ->
    let covering_vars = List.filter_map (index_of len vars) targets in
    [ Assign targets, p, [i] @ covering_vars ]
  | RulePr (_, _, _, { it = TupE args; _ }) ->
    (* Assumption:
     * The only possible set of output variable
     * is the last arg (i.e. ... |- lhs )
     * or the last two args (i.e. ... ~>* z; v) *)
    let assign_last n =
      if List.length args <= n then [] else
      let outs, ins = Lib.List.split n (List.rev args) in
      let free_exps es = es |> List.map (free_exp false) |> List.fold_left union empty in
      let free_set = free_exps outs in
      let bound_set = free_exps ins in
      if not (disjoint free_set bound_set) then [] else
      let frees = free_set.varid |> Set.elements in
      [ Assign frees, p, [i] @ List.filter_map (index_of len vars) frees ]
    in

    [ Condition, p, [i] ]
      @ assign_last 1
      @ assign_last 2
  | IterPr (p', iterexp) ->
    let p_r = rewrite_iterexp iterexp p' in
    let to_iter (tag, p, coverings) = tag, IterPr (recover_iterexp iterexp p, iterexp) $ p.at, coverings in
    List.map to_iter (rows_of_prem vars len i p_r)
  | _ -> [ Condition, p, [i] ]

let build_matrix prems known_vars =
  let all_vars = prems |> List.map (free_prem false) |> List.fold_left union empty in
  let unknown_vars = (diff all_vars known_vars).varid |> Set.elements in
  let len_prem = List.length prems in

  let rows = List.mapi (rows_of_prem unknown_vars len_prem) prems |> List.concat in
  let cols = List.init (len_prem + List.length unknown_vars) (fun i -> i) in
  rows, cols


let undefinable_vars rows prems known_vars =
  let all_vars = prems |> List.map (free_prem false) |> List.fold_left union empty in
  let unknown_vars = (diff all_vars known_vars).varid |> Set.elements in
  let definable = List.concat_map (fun (_, _, coverings) -> coverings) rows in
  List.filteri (fun k _ -> not (List.mem (List.length prems + k) definable)) unknown_vars

(* A variable that no premise defines but the label of the step exposes is chosen by the
   step, e.g. `j` in `~>_(NOTIFY loc j count) ... -- if j <= count`. The choice is marked by
   `LetPr (j, choice)`, followed by the premises that constrain `j`. *)
let choice_id = "choice"

let is_choice prem =
  match prem.it with
  | LetPr (_, {it = VarE id; _}, _) -> id.it = choice_id
  | _ -> false

let choice_prem label x =
  let var = ref None in
  let module Arg = struct
    include Il.Iter.Skip
    let visit_exp e =
      match e.it with
      | VarE id when id.it = x && !var = None -> var := Some e
      | _ -> ()
  end in
  let module Acc = Il.Iter.Make(Arg) in
  Acc.exp label;
  let e = Option.get !var in
  LetPr (e, VarE (choice_id $ e.at) $$ e.at % e.note, [x]) $ e.at


(* Animate the list of premises *)

let is_other = function {it = ElsePr; _} -> true | _ -> false

(* A pop of one value, as in `is_pop` *)
let is_pop_prem prem =
  match prem.it with
  | LetPr (_, {it = CallE (_, {it = ExpA {it = NumE (`Nat i); _}; _} :: _); note; _}, _) ->
    Il.Print.string_of_typ note = "stackT" && Z.equal i Z.one
  | _ -> false

let is_multi_pop_prem prem =
  match prem.it with
  | LetPr (_, {it = CallE _; note; _}, _) ->
    Il.Print.string_of_typ note = "stackT" && not (is_pop_prem prem)
  | _ -> false

(* Premises made by encode and unify to read the instruction and its operands *)
let is_input_prem prem =
  Set.exists (fun x ->
    List.mem x Encode.input_vars
    || String.starts_with ~prefix:"stack" x
    || String.starts_with ~prefix:"__unify" x
  ) (free_prem false prem).varid

(* Take the premises in the order the spec writes them, if possible:
   1. The input, whatever is ready, in this order: the pops of one value, the equalities made
      by unify that can be checked, the destructurings, and the equalities that define a
      variable, each from left to right.
   2. The premises as written. Each one is a condition on known variables or defines its
      unknown variables from known ones; one that is not ready waits until it is.
   The pops of several values wait until the end, so that they stay behind the conditions.
   None if some premise is never ready; Knuth's algorithm is used then. *)
let in_order rows prems known_vars =
  let indexed = List.mapi (fun i p -> (i, p)) prems in
  let multi, indexed = List.partition (fun (_, p) -> is_multi_pop_prem p) indexed in
  let input, written = List.partition (fun (_, p) -> is_input_prem p) indexed in
  let pos (i, p) = (p.at.left.line, p.at.left.column, i) in
  let input = List.stable_sort (fun a b -> compare (pos a) (pos b)) input in
  let rows_of i = List.filter (fun (_, _, coverings) -> List.hd coverings = i) rows in
  let take env (i, p) =
    let unknown = diff (free_prem false p) env in
    let defines r =
      is_assign env r
      && Set.subset unknown.varid (Set.of_list (targets r))
      && Set.is_empty (Set.inter (Set.of_list (targets r)) env.varid)
    in
    match List.find_opt (is_tight env) (rows_of i) with
    | Some r -> Some (env, unwrap r)
    | None ->
      List.find_opt defines (rows_of i)
      |> Option.map (fun r -> (union env { empty with varid = Set.of_list (targets r) }, unwrap r))
  in
  let remove ip = List.filter (fun x -> x != ip) in
  let rec take_first env = function
    | [] -> None
    | ip :: ips ->
      (match take env ip with
      | Some (env', p') -> Some (ip, env', p')
      | None -> take_first env ips)
  in
  let rec read env acc = function
    | [] -> Some (env, acc)
    | todo ->
      let is_let (_, p) = match p.it with LetPr _ -> true | _ -> false in
      let is_cond (i, _) = List.exists (is_tight env) (rows_of i) in
      let pops, others = List.partition (fun (_, p) -> is_pop_prem p) todo in
      let lets, eqs = List.partition is_let others in
      List.find_map (take_first env) [pops; List.filter is_cond eqs; lets; eqs]
      |> Fun.flip Option.bind (fun (ip, env', p') -> read env' (p' :: acc) (remove ip todo))
  in
  let rec go env acc multi pending todo =
    if multi = [] && pending = [] && todo = [] then Some (List.rev acc) else
    match take_first env pending, todo with
    | Some (ip, env', p'), _ -> go env' (p' :: acc) multi (remove ip pending) todo
    | None, ip :: todo' ->
      (match take env ip with
      | Some (env', p') -> go env' (p' :: acc) multi pending todo'
      | None -> go env acc multi (pending @ [ip]) todo')
    | None, [] ->
      take_first env multi
      |> Fun.flip Option.bind (fun (ip, env', p') -> go env' (p' :: acc) (remove ip multi) pending [])
  in
  Option.bind (read known_vars [] input) (fun (env, acc) -> go env acc multi [] written)

let animate_prems' known_vars prems =
  (* Set --otherwise prem to be the first prem (if any) *)
  let (other, non_other) = List.partition is_other prems in
  let rows, cols = build_matrix non_other known_vars in
  match in_order rows non_other known_vars with
  | Some prems' -> other @ prems'
  | None ->

  (* 1. Run knuth *)
  best := (List.length cols + 1, []);
  let (candidates, k_fail) =
    match knuth rows cols [] with
    | [] -> [ snd !best ], true
    | xs -> List.map List.rev xs, false
  in
  (* Prefer the candidates whose variables are defined by earlier premises *)
  let defining_premises candidate =
    candidate
    |> List.concat_map (fun (tag, _, coverings) ->
      match tag, coverings with
      | Assign _, i :: vars -> List.map (fun v -> (v, i)) vars
      | _ -> [])
    |> List.sort compare
    |> List.map snd
  in
  let candidates =
    List.stable_sort (fun c1 c2 -> compare (defining_premises c1) (defining_premises c2)) candidates
  in

  (* Knuth failed, and the best attempt is used instead. Warn if it is because
     some variables cannot be defined by any premise *)
  if k_fail then (
    let undefinable = undefinable_vars rows non_other known_vars in
    if undefinable <> [] then
      Error.print_warn (over_region (List.map at prems))
        ("prose translation: no premise defines " ^ String.concat ", " undefinable
         ^ "; the generated algorithm may be incomplete")
  );

  (* 2. Reorder *)
  let best' = ref (-1, []) in
  match List.find_map (fun cand -> select_pops cand other known_vars best') candidates with
  | None ->
    if (not k_fail) then
      let unhandled_prems = Lib.List.drop (fst !best') (snd !best') in
      Error.error (over_region (List.map at unhandled_prems)) "prose translation" "There might be a cyclic binding"
    else
      snd !best'
  | Some prems -> prems

let animate_prems ?label known_vars prems =
  let prems = List.filter (not_ is_choice) prems in
  let exposed = Option.fold ~none:empty ~some:(free_exp false) label in
  let non_other = List.filter (not_ is_other) prems in
  let rows, _ = build_matrix non_other known_vars in
  let chosen =
    undefinable_vars rows non_other known_vars
    |> List.filter (fun x -> Set.mem x exposed.varid)
  in
  if chosen = [] then animate_prems' known_vars prems else
  let uses_chosen prem = List.exists (fun x -> Set.mem x (free_prem false prem).varid) chosen in
  let constraints, rest = List.partition uses_chosen prems in
  animate_prems' known_vars rest
  @ List.map (choice_prem (Option.get label)) chosen
  @ constraints

(* Animate rule *)
let animate_rule r = match r.it with
  | RuleD(id, _ , _, _, _) when id.it = "pure" || id.it = "read" -> r (* TODO: remove this line *)
  | RuleD(id, binds, mixop, args, prems) -> (
    match Il2al_util.split_reduction mixop args with
    | Some (_, label, _) ->
      let new_prems = animate_prems ?label {empty with varid = Set.of_list Encode.input_vars} prems in
      RuleD(id, binds, mixop, args, new_prems) $ r.at
    | None -> r
  )

(* Animate clause *)
let animate_clause c = match c.it with
  | DefD (binds, args, e, prems) ->
    let new_prems = animate_prems (free_list (free_arg false) args) prems in
    DefD (binds, args, e, new_prems) $ c.at

(* Animate defs *)
let rec animate_def d = match d.it with
  | RelD (id, ps, mixop, t, rules) ->
    let rules' = List.map animate_rule rules in
    RelD (id, ps, mixop, t, rules') $ d.at
  | DecD (id, t1, t2, clauses) ->
    let new_clauses = List.map animate_clause clauses in
    DecD (id, t1, t2, new_clauses) $ d.at
  | RecD ds -> RecD (List.map animate_def ds) $ d.at
  | TypD _ | GramD _ | HintD _ -> d

(* Main entry *)
let transform (defs : script) =
  List.map animate_def defs
