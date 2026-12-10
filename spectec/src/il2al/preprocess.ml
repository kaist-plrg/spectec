open Il
open Ast
open Util.Source
open Def
open Il2al_util

let typing_functions = ref []

let rec transform_rulepr_prem prem =
  match prem.it with
  | IterPr (prem, iterexp) ->
    prem
    |> transform_rulepr_prem
    |> (fun new_prem -> IterPr (new_prem, iterexp) $ prem.at)
  | IfPr ({ it = CmpE (`EqOp, _, { it = CallE (id, args); note; at }, rhs); _ })
  when List.mem id.it !typing_functions ->
    IfPr (CallE (id, args @ [ExpA rhs $ rhs.at]) $$ at % note) $ prem.at
  | _ -> prem

let transform_rulepr_rule (rule: rule) : rule =
  let RuleD (id, binds, mixop, exp, prems) = rule.it in
  RuleD (id, binds, mixop, exp, List.map transform_rulepr_prem prems) $ rule.at

let transform_rulepr_clause (clause: clause) : clause =
  let DefD (binds, args, exp, prems) = clause.it in
  DefD (binds, args, exp, List.map transform_rulepr_prem prems) $ clause.at

let transform_rulepr_def (def: def) : def =
  match def.it with
  | RelD (id, ps, mixop, t, rules) ->
    RelD (id, ps, mixop, t, List.map transform_rulepr_rule rules) $ def.at
  | DecD (id, ps, t, clauses) ->
    DecD (id, ps, t, List.map transform_rulepr_clause clauses) $ def.at
  | _ -> def

let transform_rulepr = List.map transform_rulepr_def

(* Remove or *)
let remove_or_exp e =
  match e.it with (* TODO: recursive *)
  | BinE (`OrOp, _, e1, e2) -> [ e1; e2 ]
  | _ -> [ e ]

let rec remove_or_prem prem =
  match prem.it with
  | IfPr e -> e |> remove_or_exp |> List.map (fun e' -> IfPr e' $ prem.at)
  | IterPr (prem, iterexp) ->
    prem
    |> remove_or_prem
    |> List.map (fun new_prem -> IterPr (new_prem, iterexp) $ prem.at)
  | _ -> [ prem ]

let remove_or_rule rule =
  match rule.it with
  | RuleD (id, binds, mixop, args, prems) ->
    let premss = List.map remove_or_prem prems in
    let premss' = List.fold_right (fun ps pss ->
      (* Duplice pss *)
      List.concat_map (fun cur ->
        List.map (fun p -> p :: cur) ps
      ) pss
    ) premss [[]] in

    if List.length premss' = 1 then [ rule ] else

    List.mapi (fun i prems' ->
      let id' = id.it ^ "-" ^ string_of_int i $ id.at in
      RuleD (id', binds, mixop, args, prems') $ rule.at
    ) premss'

let remove_or_clause clause =
  match clause.it with
  | DefD (binds, args, exp, prems) ->
    let premss = List.map remove_or_prem prems in
    let premss' = List.fold_right (fun ps pss ->
      (* Duplice pss *)
      List.concat_map (fun cur ->
        List.map (fun p -> p :: cur) ps
      ) pss
    ) premss [[]] in

    if List.length premss' = 1 then [ clause ] else

    List.map (fun prems' -> DefD (binds, args, exp, prems') $ clause.at) premss'

let remove_or def =
  match def.it with
  | RelD (id, params, mixop, typ, rules) ->
    RelD (id, params, mixop, typ, List.concat_map remove_or_rule rules) $ def.at
  | DecD (id, params, typ, clauses) ->
    DecD (id, params, typ, List.concat_map remove_or_clause clauses) $ def.at
  | _ -> def

(* HARDCODE: Remove a reduction rule for the block context, specifically, for THROW_REF *)
let is_block_context_exp e =
  match e.it with
  (* instr* =/= [] *)
  | CmpE (`NeOp, _, e1, e2) ->
    begin match e1.it, e2.it with
    | IterE (var, (List, _)), ListE []
    | ListE [], IterE (var, (List, _)) ->
      begin match var.it with
      | VarE id -> id.it = "instr"
      | _ -> false
      end
    | _ -> false
    end
  | _ -> false
let is_block_context_prem prem =
  match prem.it with
  | IfPr e -> is_block_context_exp e
  | _ -> false
let is_block_context_rule rule =
  match rule.it with
  | RuleD (_, _, _, _, [prem]) -> is_block_context_prem prem
  | _ -> false
let remove_block_context def =
  match def.it with
  | RelD (id, params, mixop, typ, rules) ->
    RelD (id, params, mixop, typ, Util.Lib.List.filter_not is_block_context_rule rules) $ def.at
  | _ -> def


(* Pre-process a premise *)
let rec preprocess_prem prem =
  match prem.it with
  | IterPr (prem, iterexp) ->
    prem
    |> preprocess_prem
    |> List.map (fun new_prem -> IterPr (new_prem, iterexp) $ prem.at)
  | RulePr (id, _args, mixop, exp) ->
    let lhs_rhs_opt = 
      match Xl.Mixop.flatten mixop, exp.it with
      (* `id`: |- `lhs` : `rhs` *)
      | [[turnstile]; [colon]; []], TupE [lhs; rhs]
      (* `id`: C |- `lhs` : `rhs` *)
      | [[]; [turnstile]; [colon]; []], TupE [_; lhs; rhs]
      when turnstile.it = Turnstile && colon.it = Colon ->
        typing_functions := id.it :: !typing_functions;
        Some (lhs, rhs)
      (* `lhs` ~~ `rhs` *)
      | [[]; [approx]; []], TupE [lhs; rhs] when approx.it = Approx -> Some (lhs, rhs)
      | _ -> None
    in
    (match lhs_rhs_opt with
    | Some (lhs, rhs) -> 
      let function_call =
        CallE (id, [ExpA lhs $ lhs.at]) $$ exp.at % rhs.note
      in
      let new_prem =
        IfPr (CmpE (`EqOp, `BoolT, function_call, rhs) $$ prem.at % (BoolT $ no_region))
      in

      (* Add function definition to AL environment *)
      if not (Env.mem_def !Al.Valid.il_env id) then (
        let param = ExpP ("_" $ no_region, lhs.note) $ lhs.at in
        Al.Valid.il_env := Env.bind_def !Al.Valid.il_env id ([param], rhs.note, [])
      );

      [ new_prem $ prem.at ]
    | None -> [ prem ])
  (* Split -- if e1 /\ e2 *)
  | IfPr ( { it = BinE (`AndOp, _, e1, e2); _ } ) ->
    preprocess_prem (IfPr e1 $ prem.at) @ preprocess_prem (IfPr e2 $ prem.at)
  | _ -> [ prem ]

(* Inline the definitions of the variables in the label of a step.
   ex) `lhs ~>_(acts) rhs -- if acts = [RD ...] -- if p`
       --> `lhs ~>_([RD ...]) rhs -- if p` *)
let inline_label (rule: rule) : rule =
  let RuleD (id, binds, mixop, exp, prems) = rule.it in
  match Il2al_util.split_reduction mixop exp with
  | Some (lhs, Some label, rhs) ->
    (* A label is a list of actions, possibly built with `ListE` and `CatE` *)
    let rec occurs x e =
      Il.Eq.eq_exp e x ||
      match e.it with
      | ListE es -> List.exists (occurs x) es
      | CatE (e1, e2) -> occurs x e1 || occurs x e2
      | _ -> false
    in
    let rec replace (x, def) e =
      if Il.Eq.eq_exp e x then def else
      match e.it with
      | ListE es -> { e with it = ListE (List.map (replace (x, def)) es) }
      | CatE (e1, e2) -> { e with it = CatE (replace (x, def) e1, replace (x, def) e2) }
      | _ -> e
    in
    let label_def prem =
      match prem.it with
      | IfPr { it = CmpE (`EqOp, _, x, def); _ } when occurs x label -> Some (x, def)
      | _ -> None
    in
    let defs, prems' = List.partition_map (fun prem ->
      match label_def prem with
      | Some d -> Left d
      | None -> Right prem
    ) prems in
    (* Dropping the definition would leave other uses of its variable unbound *)
    let used = Il.Free.(free_list free_exp [lhs; rhs] ++ free_prems prems') in
    List.iter (fun (x, _) ->
      if Il.Free.(inter (free_exp x) used <> empty) then
        error x.at (Printf.sprintf
          "cannot inline the step label `%s`, which is also used outside the label"
          (Il.Print.string_of_exp x))
    ) defs;
    let label' = List.fold_left (fun l d -> replace d l) label defs in
    let exp' = { exp with it = TupE [lhs; label'; rhs] } in
    RuleD (id, binds, mixop, exp', prems') $ rule.at
  | _ -> rule

let preprocess_rule (rule: rule) : rule =
  let RuleD (id, binds, mixop, exp, prems) = (inline_label rule).it in
  RuleD (id, binds, mixop, exp, List.concat_map preprocess_prem prems) $ rule.at

let preprocess_clause (clause: clause) : clause =
  let DefD (binds, args, exp, prems) = clause.it in
  DefD (binds, args, exp, List.concat_map preprocess_prem prems) $ clause.at

let preprocess_def (def: def) : def =
  let def' =
    def
    |> remove_or
    |> remove_block_context
  in

  match def'.it with
  | TypD (id, ps, insts) ->
    Al.Valid.il_env := Env.bind_typ !Al.Valid.il_env id (ps, insts); def'
  | RelD (id, ps, mixop, t, rules) ->
    Al.Valid.il_env := Env.bind_rel !Al.Valid.il_env id (ps, mixop, t, rules);
    RelD (id, ps, mixop, t, List.map preprocess_rule rules) $ def.at
  | DecD (id, ps, t, clauses) ->
    Al.Valid.il_env := Env.bind_def !Al.Valid.il_env id (ps, t, clauses);
    DecD (id, ps, t, List.map preprocess_clause clauses) $ def.at
  | GramD (id, ps, t, prods) ->
    Al.Valid.il_env := Env.bind_gram !Al.Valid.il_env id (ps, t, prods); def'
  | RecD _ -> assert (false);
  | HintD hintdef -> hintdefs := hintdef :: !hintdefs; def'

let flatten_rec def =
  match def.it with
  | RecD defs -> defs
  | _ -> [ def ]


let preprocess (il: script) : rule_def list * helper_def list =

  let is_al_target def =
    match def.it with
    | DecD (id, _, _, _) when id.it = "utf8" -> None
    | RelD (id, ps, mixop, t, rules) when List.mem id.it [ "Step"; "Step_read"; "Step_pure" ] ->
      (* HARDCODE: Exclude administrative rules *)
      let filter_rule rule =
        ["pure"; "read"; "trap"; "ctxt"]
        |> List.mem (name_of_rule rule)
        |> not
      in
      Some (RelD (id, ps, mixop, t, List.filter filter_rule rules) $ def.at)
    | RelD _ -> None
    | _ -> Some def
  in

  il
  |> List.concat_map flatten_rec
  |> List.filter_map is_al_target
  |> List.map preprocess_def
  |> Encode.transform
  |> Animate.transform
  |> transform_rulepr
  |> Unify.unify
