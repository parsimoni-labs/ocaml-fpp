open Gen_ml_names

let ocaml_variant_of_const name =
  let title_case s =
    if s = "" then s
    else
      String.make 1 (Char.uppercase_ascii s.[0])
      ^ String.lowercase_ascii (String.sub s 1 (String.length s - 1))
  in
  String.concat "_" (List.map title_case (String.split_on_char '_' name))

let collect_actions members =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_action a -> Some a
      | _ -> None)
    members

let collect_guards members =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_guard g -> Some g
      | _ -> None)
    members

let collect_signals members =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_signal s -> Some s
      | _ -> None)
    members

(* A state machine to generate: its state tree, the name of each leaf state and
   choice, by qualified name, as a list of parts, and the actions and guards
   that take a value. *)
type sm = {
  names : Check_env.sm_names;
  leaf_parts : string -> string list;
  choice_parts : string -> string list;
  action_types : (string * bool) list;
  guard_types : (string * bool) list;
  has_ctx : bool;
}

(* The name of each of [qs], by its qualified name: its own name, or its path
   where another of [qs] has a name that is spelt the same in OCaml. *)
let name_parts qs =
  let own q = List.hd (List.rev (String.split_on_char '.' q)) in
  let key q = snake_of_camel (own q) in
  let count = Hashtbl.create 16 in
  List.iter
    (fun q ->
      let k = key q in
      Hashtbl.replace count k
        (1 + Option.value ~default:0 (Hashtbl.find_opt count k)))
    qs;
  fun q ->
    if Hashtbl.find count (key q) > 1 then String.split_on_char '.' q
    else [ own q ]

let leaf_ctor sm q =
  String.concat "_" (List.map constructor_name (sm.leaf_parts q))

let leaf_type sm q =
  String.concat "_" (List.map snake_of_camel (sm.leaf_parts q))

let choice_fn sm q =
  "enter_" ^ String.concat "_" (List.map snake_of_camel (sm.choice_parts q))

let pf = Fmt.pf

(* A state machine that Check rejects: the generated code would not be
   OCaml. *)
let unchecked what =
  Fmt.invalid_arg "Gen_ml.pp: unchecked state machine, %s" what

let pp_enum ppf (e : Ast.def_enum) =
  let name = sanitize_ident e.name.data in
  pf ppf "@,@,type %s =" name;
  List.iter
    (fun ann ->
      let (c : Ast.def_enum_constant) = (Ast.unannotate ann).Ast.data in
      pf ppf "@,  | %s" (ocaml_variant_of_const c.name.data))
    e.constants

let pp_struct_def ppf (s : Ast.def_struct) =
  let name = sanitize_ident s.name.data in
  pf ppf "@,@,type %s = {" name;
  List.iter
    (fun ann ->
      let (m : Ast.struct_type_member) = (Ast.unannotate ann).Ast.data in
      let t = ocaml_type_of_fpp_type m.type_.data in
      let t = match m.size with None -> t | Some _ -> t ^ " array" in
      pf ppf "@,  %s : %s;" (sanitize_ident m.name.data) t)
    s.members;
  pf ppf "@,}"

let pp_array_def ppf (a : Ast.def_array) =
  let name = sanitize_ident a.name.data in
  let t = ocaml_type_of_fpp_type a.elt_type.data in
  pf ppf "@,@,type %s = %s array" name t

let pp_alias_type_def ppf (a : Ast.def_alias_type) =
  let name = sanitize_ident a.name.data in
  let t = ocaml_type_of_fpp_type a.type_.data in
  pf ppf "@,@,type %s = %s" name t

let pp_type_defs ppf members =
  List.iter
    (fun (ann : Ast.state_machine_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_enum e -> pp_enum ppf e
      | Ast.Def_struct s -> pp_struct_def ppf s
      | Ast.Def_array a -> pp_array_def ppf a
      | Ast.Def_alias_type a -> pp_alias_type_def ppf a
      | _ -> ())
    members

let pp_phantom_types ppf sm leaves =
  List.iter (fun (q, _) -> pf ppf "@,type %s" (leaf_type sm q)) leaves

let pp_state_gadt ppf sm leaves =
  pf ppf "@,@,type _ state =";
  List.iter
    (fun (q, _) ->
      pf ppf "@,  | %s : %s state" (leaf_ctor sm q) (leaf_type sm q))
    leaves;
  pf ppf "@,@,type any = State : _ state -> any"

let pp_signal_type ppf signals =
  if signals <> [] then (
    pf ppf "@,@,type signal =";
    List.iter
      (fun (s : Ast.def_signal) ->
        match s.type_ with
        | None -> pf ppf "@,  | %s" (constructor_name s.name.data)
        | Some tn ->
            pf ppf "@,  | %s of %s"
              (constructor_name s.name.data)
              (ocaml_type_of_fpp_type tn.data))
      signals)

let pp_actions_sig ppf actions =
  if actions <> [] then (
    pf ppf "@,@,module type ACTIONS = sig";
    pf ppf "@,  type ctx";
    List.iter
      (fun (a : Ast.def_action) ->
        let extra =
          match a.type_ with
          | None -> ""
          | Some tn -> " -> " ^ ocaml_type_of_fpp_type tn.data
        in
        pf ppf "@,  val %s : ctx%s -> unit" (snake_of_camel a.name.data) extra)
      actions;
    pf ppf "@,end")

let pp_guards_sig ppf guards =
  if guards <> [] then (
    pf ppf "@,@,module type GUARDS = sig";
    pf ppf "@,  type ctx";
    List.iter
      (fun (g : Ast.def_guard) ->
        let extra =
          match g.type_ with
          | None -> ""
          | Some tn -> " -> " ^ ocaml_type_of_fpp_type tn.data
        in
        pf ppf "@,  val %s : ctx%s -> bool" (snake_of_camel g.name.data) extra)
      guards;
    pf ppf "@,end")

(* Where entering the target [qi] of a transition in the state [scope] ends,
   with the initial transitions taken. *)
let entered sm ~scope qi =
  match
    Option.bind
      (Check_env.target_node sm.names ~scope qi)
      (Check_env.enter sm.names)
  with
  | Some e -> e
  | None -> unchecked "a target that enters no state"

(* Whether a choice enters a choice, so that the choice functions need
   [let rec]. *)
let choices_need_rec sm choices =
  List.exists
    (fun (q, (c : Ast.def_choice Ast.node)) ->
      List.exists
        (fun (te : Ast.transition_expr Ast.node) ->
          match entered sm ~scope:(Check_env.scope_of q) te.data.target with
          | _, (_, Check_env.Choice _) -> true
          | _, (_, Check_env.State _) -> false)
        (Check_env.choice_transitions c.data))
    choices

(* [is_typed types name] is [true] when [types] marks the action or guard
   [name] as taking a value. *)
let is_typed types name =
  match List.assoc_opt name types with Some true -> true | _ -> false

(* Whether [c] uses a typed action or guard, so that its function takes the
   value of the signal. *)
let choice_needs_value sm (c : Ast.def_choice) =
  is_typed sm.guard_types c.guard.data
  || List.exists
       (fun (act : Ast.ident Ast.node) -> is_typed sm.action_types act.data)
       (c.if_.data.actions @ c.else_.data.actions)

let pp_action_list ppf sm ~sig_var ~indent acts =
  List.iter
    (fun (act : Ast.ident Ast.node) ->
      let n = snake_of_camel act.data in
      match List.assoc_opt act.data sm.action_types with
      | Some true ->
          let v =
            match sig_var with
            | Some v -> v
            | None -> unchecked "a typed action or guard without a value"
          in
          pf ppf "@,%sA.%s t.ctx %s;" indent n v
      | _ -> pf ppf "@,%sA.%s t.ctx;" indent n)
    acts

(* The entry actions that entering the leaf state [q] runs: those of its
   ancestors from the outermost, then its own. *)
let entry_actions sm q (leaf : Ast.def_state Ast.node) =
  List.concat_map
    (fun ((_, st) : _ * Ast.def_state Ast.node) ->
      Check_env.entry_actions st.data)
    (List.rev ((q, leaf) :: Check_env.ancestors sm.names q))

let pp_enter_target ppf sm ~sig_var ~indent ~scope qi =
  match entered sm ~scope qi with
  | _, (q, Check_env.Choice c) ->
      if choice_needs_value sm c.data then
        let v =
          match sig_var with
          | Some v -> v
          | None -> unchecked "a choice that needs a value without one"
        in
        pf ppf "@,%s%s t %s" indent (choice_fn sm q) v
      else pf ppf "@,%s%s t" indent (choice_fn sm q)
  | _, (q, Check_env.State leaf) ->
      pp_action_list ppf sm ~sig_var ~indent (entry_actions sm q leaf);
      let ctor = leaf_ctor sm q in
      if sm.has_ctx then pf ppf "@,%s{ t with state = State %s }" indent ctor
      else pf ppf "@,%s{ state = State %s }" indent ctor

(* A typed action in a choice makes the choice take [v], so [sig_var] is
   always set when its actions need a value. *)
let pp_choice_fn ppf sm ~needs_rec ~first (q, (c : Ast.def_choice Ast.node)) =
  let keyword =
    if !first then (
      first := false;
      if needs_rec then "let rec" else "let")
    else "and"
  in
  let needs_val = choice_needs_value sm c.data in
  if needs_val then pf ppf "@,@,  %s %s t v =" keyword (choice_fn sm q)
  else pf ppf "@,@,  %s %s t =" keyword (choice_fn sm q);
  let sig_var = if needs_val then Some "v" else None in
  let body (te : Ast.transition_expr Ast.node) =
    let indent = "      " in
    pp_action_list ppf sm ~sig_var ~indent te.data.actions;
    pp_enter_target ppf sm ~sig_var ~indent ~scope:(Check_env.scope_of q)
      te.data.target;
    pf ppf ")"
  in
  let g = c.data.guard.data in
  if is_typed sm.guard_types g then
    pf ppf "@,    if G.%s t.ctx v then (" (snake_of_camel g)
  else pf ppf "@,    if G.%s t.ctx then (" (snake_of_camel g);
  body c.data.if_;
  pf ppf "@,    else (";
  body c.data.else_

(* The transition [tr] of the state [scope]. *)
let pp_transition ppf sm ~sig_var (scope, (tr : Ast.spec_state_transition)) =
  let indent = "        " in
  match tr.action with
  | Ast.Transition te ->
      pp_action_list ppf sm ~sig_var ~indent te.data.actions;
      pp_enter_target ppf sm ~sig_var ~indent ~scope te.data.target
  | Ast.Do acts ->
      pp_action_list ppf sm ~sig_var ~indent acts;
      pf ppf "@,        t"

let pp_guarded ppf sm ~sig_var guarded unguarded =
  List.iteri
    (fun i ((_, (tr : Ast.spec_state_transition)) as t) ->
      let g = Option.get tr.guard in
      let kw = if i = 0 then "if" else "else if" in
      if is_typed sm.guard_types g.data then
        let v =
          match sig_var with
          | Some v -> v
          | None -> unchecked "a typed action or guard without a value"
        in
        pf ppf "@,        %s G.%s t.ctx %s then begin" kw
          (snake_of_camel g.data) v
      else
        pf ppf "@,        %s G.%s t.ctx then begin" kw (snake_of_camel g.data);
      pp_transition ppf sm ~sig_var t;
      pf ppf "@,        end")
    guarded;
  match unguarded with
  | [ t ] ->
      pf ppf "@,        else begin";
      pp_transition ppf sm ~sig_var t;
      pf ppf "@,        end"
  | _ -> pf ppf "@,        else t"

(* Whether some transition in [transitions] is triggered by signal [s]. *)
let handles transitions (s : Ast.def_signal) =
  List.exists
    (fun (_, (tr : Ast.spec_state_transition)) -> tr.signal.data = s.name.data)
    transitions

(* Emit the match case for signal [s] in the leaf state [leaf_ctor], whose
   transitions triggered by [s] are [matching]. *)
let pp_signal_case ppf sm ~leaf_ctor ~exit_acts (s : Ast.def_signal) matching =
  let sig_ctor = constructor_name s.name.data in
  let sig_var =
    match s.type_ with
    | None -> None
    | Some _ -> Some (sanitize_ident s.name.data)
  in
  let sig_pat =
    match sig_var with None -> sig_ctor | Some v -> Fmt.str "%s %s" sig_ctor v
  in
  pf ppf "@,    | State %s, %s ->" leaf_ctor sig_pat;
  pp_action_list ppf sm ~sig_var ~indent:"        " exit_acts;
  let guarded, unguarded =
    List.partition
      (fun (_, (tr : Ast.spec_state_transition)) -> Option.is_some tr.guard)
      matching
  in
  if guarded <> [] then pp_guarded ppf sm ~sig_var guarded unguarded
  else match unguarded with [ t ] -> pp_transition ppf sm ~sig_var t | _ -> ()

let pp_step_leaf ppf sm signals (q, (leaf : Ast.def_state Ast.node)) =
  let transitions = Check_env.transitions sm.names q in
  let leaf_ctor = leaf_ctor sm q in
  let exit_acts = Check_env.exit_actions leaf.data in
  List.iter
    (fun (s : Ast.def_signal) ->
      let matching =
        List.filter
          (fun (_, (tr : Ast.spec_state_transition)) ->
            tr.signal.data = s.name.data)
          transitions
      in
      if matching <> [] then
        pp_signal_case ppf sm ~leaf_ctor ~exit_acts s matching)
    signals;
  let n_handled = List.length (List.filter (handles transitions) signals) in
  if n_handled > 0 && n_handled < List.length signals then
    pf ppf "@,    | State %s, _ -> t" leaf_ctor

let pp_step ppf sm leaves signals =
  pf ppf "@,@,  let step t signal =";
  pf ppf "@,    match t.state, signal with";
  List.iter (pp_step_leaf ppf sm signals) leaves;
  let needs_final_catchall =
    List.exists
      (fun (q, _) ->
        let trs = Check_env.transitions sm.names q in
        not (List.exists (handles trs) signals))
      leaves
  in
  if needs_final_catchall then pf ppf "@,    | _ -> t"

let pp_init_actions ppf sm init_acts =
  List.iter
    (fun (act : Ast.ident Ast.node) ->
      let n = snake_of_camel act.data in
      match List.assoc_opt act.data sm.action_types with
      | Some true -> pf ppf "@,    ignore (A.%s ctx);" n
      | _ -> pf ppf "@,    A.%s ctx;" n)
    init_acts

let pp_create_init ppf sm leaves ~mk_record (init : Ast.spec_initial_transition)
    =
  let tes, entered = entered sm ~scope:"" init.data.target in
  let all_acts =
    init.data.actions
    @ List.concat_map
        (fun (te : Ast.transition_expr Ast.node) -> te.data.actions)
        tes
  in
  match entered with
  | q, Check_env.State leaf ->
      pp_init_actions ppf sm (all_acts @ entry_actions sm q leaf);
      pf ppf "@,    %s" (mk_record q)
  | q, Check_env.Choice _ ->
      let dummy =
        match leaves with
        | (leaf, _) :: _ -> leaf
        | [] -> unchecked "a choice that reaches no state"
      in
      pp_init_actions ppf sm all_acts;
      pf ppf "@,    let t = %s in" (mk_record dummy);
      pf ppf "@,    %s t" (choice_fn sm q)

let pp_create ppf sm leaves initial =
  let ctx_param = if sm.has_ctx then "ctx" else "()" in
  pf ppf "@,@,  let create %s =" ctx_param;
  let mk_record q =
    if sm.has_ctx then Fmt.str "{ state = State %s; ctx }" (leaf_ctor sm q)
    else Fmt.str "{ state = State %s }" (leaf_ctor sm q)
  in
  match (initial, leaves) with
  | Some init, _ -> pp_create_init ppf sm leaves ~mk_record init
  | None, (q, _) :: _ -> pf ppf "@,    %s" (mk_record q)
  | None, [] -> unchecked "no initial transition"

let pp_functor ppf sm leaves choices signals ~has_actions ~has_guards initial =
  let a_param = if has_actions then " (A : ACTIONS)" else "" in
  let g_constraint =
    if has_guards && has_actions then " (G : GUARDS with type ctx = A.ctx)"
    else if has_guards then " (G : GUARDS)"
    else ""
  in
  pf ppf "@,@,module Make%s%s : sig" a_param g_constraint;
  pf ppf "@,  type t";
  let ctx_param =
    if has_actions then "A.ctx -> "
    else if has_guards then "G.ctx -> "
    else "unit -> "
  in
  pf ppf "@,  val create : %st" ctx_param;
  pf ppf "@,  val state : t -> any";
  if signals <> [] then pf ppf "@,  val step : t -> signal -> t";
  pf ppf "@,end = struct";
  if sm.has_ctx then
    let ctx_type = if has_actions then "A.ctx" else "G.ctx" in
    pf ppf "@,  type t = { state : any; ctx : %s }" ctx_type
  else pf ppf "@,  type t = { state : any }";
  pf ppf "@,@,  let state t = t.state";
  let first = ref true in
  let needs_rec = choices_need_rec sm choices in
  List.iter (pp_choice_fn ppf sm ~needs_rec ~first) choices;
  if signals <> [] then pp_step ppf sm leaves signals;
  pp_create ppf sm leaves initial;
  pf ppf "@,end"

let pp ppf (def : Ast.def_state_machine) =
  match def.members with
  | None -> ()
  | Some members ->
      let name = def.name.data in
      let actions = collect_actions members in
      let guards = collect_guards members in
      let signals = collect_signals members in
      let names = Check_env.sm_names members in
      let leaves = Check_env.leaves names in
      let choices =
        List.filter_map
          (function
            | q, Check_env.Choice c -> Some (q, c)
            | _, Check_env.State _ -> None)
          (Check_env.nodes names)
      in
      let has_actions = actions <> [] in
      let has_guards = guards <> [] in
      let sm =
        {
          names;
          leaf_parts = name_parts (List.map fst leaves);
          choice_parts = name_parts (List.map fst choices);
          action_types =
            List.map
              (fun (a : Ast.def_action) ->
                (a.name.data, Option.is_some a.type_))
              actions;
          guard_types =
            List.map
              (fun (g : Ast.def_guard) -> (g.name.data, Option.is_some g.type_))
              guards;
          has_ctx = has_actions || has_guards;
        }
      in
      pf ppf "@[<v>(* Generated by ofpp to-ml from state machine %s *)" name;
      pp_type_defs ppf members;
      pp_phantom_types ppf sm leaves;
      pp_state_gadt ppf sm leaves;
      pp_signal_type ppf signals;
      pp_actions_sig ppf actions;
      pp_guards_sig ppf guards;
      pp_functor ppf sm leaves choices signals ~has_actions ~has_guards
        (Check_env.initial_transition (Check_env.root names));
      pf ppf "@]@."
