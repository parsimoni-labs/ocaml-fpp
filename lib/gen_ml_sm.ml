(** State machine to OCaml code generation.

    Produces idiomatic OCaml modules from FPP state machine definitions using
    phantom-typed GADTs for states, module types for actions and guards, and
    functors for dependency injection.

    The generated code follows the encoding from
    {{:https://gazagnaire.org/blog/2026-02-19-nasa-fprime.html}this blog post}:
    each state is a phantom type, and the state GADT ensures that transitions
    are well-typed. *)

open Gen_ml_names

let ocaml_variant_of_const name =
  let title_case s =
    if s = "" then s
    else
      String.make 1 (Char.uppercase_ascii s.[0])
      ^ String.lowercase_ascii (String.sub s 1 (String.length s - 1))
  in
  String.concat "_" (List.map title_case (String.split_on_char '_' name))

(* ── AST collection helpers ───────────────────────────────────────── *)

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

let collect_choices members =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_choice c -> Some c
      | _ -> None)
    members

let collect_initial members =
  List.find_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Initial i -> Some i
      | _ -> None)
    members

let state_initial (st : Ast.def_state) =
  List.find_map
    (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Initial te -> Some te
      | _ -> None)
    st.members

let state_entry_actions (st : Ast.def_state) =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Entry acts -> acts
      | _ -> [])
    st.members

let state_exit_actions (st : Ast.def_state) =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with Ast.Exit acts -> acts | _ -> [])
    st.members

let state_transitions (st : Ast.def_state) =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Transition tr -> Some tr
      | _ -> None)
    st.members

let state_choices (st : Ast.def_state) =
  List.filter_map
    (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_choice c -> Some c
      | _ -> None)
    st.members

let target_name (qi : Ast.qual_ident Ast.node) =
  match qi.data with
  | Ast.Unqualified id -> id.data
  | Ast.Qualified _ -> Ast.string_of_qual_ident qi.data

(* ── Leaf state collection ────────────────────────────────────────── *)

(** Collect all states in the state machine (recursive). *)
let rec collect_all_states (st : Ast.def_state) =
  let children = Check_env.collect_substates st in
  st :: List.concat_map collect_all_states children

(** Collect leaf states (states with no substates). *)
let rec collect_leaf_states (st : Ast.def_state) =
  let children = Check_env.collect_substates st in
  if children = [] then [ st ] else List.concat_map collect_leaf_states children

(** Collect all choices from all states (recursive). *)
let rec collect_all_choices_of_states states =
  List.concat_map
    (fun (st : Ast.def_state) ->
      let local = state_choices st in
      let subs = Check_env.collect_substates st in
      local @ collect_all_choices_of_states subs)
    states

let is_choice all_choices name =
  List.exists (fun (c : Ast.def_choice) -> c.name.data = name) all_choices

type resolved = Leaf of string | Choice of string

let state_named all_states name =
  List.find_opt (fun (st : Ast.def_state) -> st.name.data = name) all_states

(** Resolve a target name to either a leaf state or a choice, following initial
    transitions through composite states, and collect the initial-transition
    actions encountered along the way (for use in [create]). *)
let rec resolve_target_with_actions all_states all_choices tgt =
  if is_choice all_choices tgt then (Choice tgt, [])
  else
    match state_named all_states tgt with
    | None -> (Leaf tgt, [])
    | Some st -> (
        match Check_env.collect_substates st with
        | [] -> (Leaf tgt, [])
        | children -> resolve_composite all_choices st children)

(** Resolve composite state [st] with non-empty [children] through its initial
    transition, or to its first child when it has none. *)
and resolve_composite all_choices (st : Ast.def_state) children =
  match (state_initial st, children) with
  | Some te, _ ->
      let sub = target_name te.data.target in
      (* Scope to children to avoid infinite loops when parent and child share
         the same name (state shadowing). *)
      let child_states = List.concat_map collect_all_states children in
      let resolved, deeper_acts =
        resolve_target_with_actions child_states all_choices sub
      in
      (resolved, te.data.actions @ deeper_acts)
  | None, child :: _ -> (Leaf child.name.data, [])
  | None, [] -> (Leaf st.name.data, [])

(** Like {!resolve_target_with_actions}, without the actions. *)
let resolve_target all_states all_choices tgt =
  fst (resolve_target_with_actions all_states all_choices tgt)

(** Compute the effective transitions for a leaf state: its own transitions plus
    inherited transitions from all ancestor states (leaf's own take precedence
    for the same signal). *)
let effective_transitions leaf_st all_states =
  let own = state_transitions leaf_st in
  let own_signals =
    List.map (fun (tr : Ast.spec_state_transition) -> tr.signal.data) own
  in
  (* Walk up ancestor chain *)
  let rec find_parent_transitions (st : Ast.def_state) =
    (* Find the parent that contains this state.
       Exclude [st] itself so that name-shadowed states (parent and child
       sharing the same name) do not loop. *)
    let parent =
      List.find_opt
        (fun (p : Ast.def_state) ->
          p != st
          && List.exists
               (fun (s : Ast.def_state) -> s.name.data = st.name.data)
               (Check_env.collect_substates p))
        all_states
    in
    match parent with
    | None -> []
    | Some p ->
        let parent_trs = state_transitions p in
        let inherited =
          List.filter
            (fun (tr : Ast.spec_state_transition) ->
              not (List.mem tr.signal.data own_signals))
            parent_trs
        in
        inherited @ find_parent_transitions p
  in
  own @ find_parent_transitions leaf_st

(** Compute entry actions for entering a leaf state: entry actions of all
    ancestor states from outermost to innermost, then the leaf's own. *)
let entry_actions_for_leaf leaf_st all_states =
  let rec ancestors (st : Ast.def_state) =
    let parent =
      List.find_opt
        (fun (p : Ast.def_state) ->
          p != st
          && List.exists
               (fun (s : Ast.def_state) -> s.name.data = st.name.data)
               (Check_env.collect_substates p))
        all_states
    in
    match parent with None -> [] | Some p -> p :: ancestors p
  in
  let ancestor_list = List.rev (ancestors leaf_st) in
  let ancestor_entry =
    List.concat_map (fun st -> state_entry_actions st) ancestor_list
  in
  ancestor_entry @ state_entry_actions leaf_st

(** Entry actions for entering the leaf named [leaf]; [[]] when no state has
    that name. *)
let leaf_entry_actions all_states leaf =
  match state_named all_states leaf with
  | Some st -> entry_actions_for_leaf st all_states
  | None -> []

(* ── Pretty-printing ──────────────────────────────────────────────── *)

let pf = Fmt.pf

(* ── Type definitions ─────────────────────────────────────────────── *)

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

(* ── Phantom types ───────────────────────────────────────────────── *)

let pp_phantom_types ppf leaves =
  List.iter
    (fun (st : Ast.def_state) ->
      pf ppf "@,type %s" (snake_of_camel st.name.data))
    leaves

let pp_state_gadt ppf leaves =
  pf ppf "@,@,type _ state =";
  List.iter
    (fun (st : Ast.def_state) ->
      pf ppf "@,  | %s : %s state"
        (constructor_name st.name.data)
        (snake_of_camel st.name.data))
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

(* ── Choice enter functions ───────────────────────────────────────── *)

(** Check whether any choice targets another choice (needs [let rec]). *)
let choices_need_rec all_choices =
  List.exists
    (fun (c : Ast.def_choice) ->
      List.exists
        (fun cm ->
          let tgt =
            match cm with
            | Ast.If (_, te) -> target_name te.data.target
            | Ast.Else te -> target_name te.data.target
          in
          is_choice all_choices tgt)
        c.members)
    all_choices

(** [is_typed types name] is [true] when [types] marks the action or guard
    [name] as taking a value. *)
let is_typed types name =
  match List.assoc_opt name types with Some true -> true | _ -> false

(** Whether a choice references any typed action or guard (needs a value
    parameter so the signal payload can be forwarded). *)
let choice_needs_value ~action_types ~guard_types (c : Ast.def_choice) =
  List.exists
    (fun cm ->
      let guard_typed =
        match cm with
        | Ast.If (Some g, _) -> is_typed guard_types g.data
        | _ -> false
      in
      let acts =
        match cm with
        | Ast.If (_, te) -> te.data.actions
        | Ast.Else te -> te.data.actions
      in
      let act_typed =
        List.exists
          (fun (act : Ast.ident Ast.node) -> is_typed action_types act.data)
          acts
      in
      guard_typed || act_typed)
    c.members

let pp_action_list ppf ~action_types ~sig_var ~indent acts =
  List.iter
    (fun (act : Ast.ident Ast.node) ->
      let n = snake_of_camel act.data in
      match List.assoc_opt act.data action_types with
      | Some true ->
          let v =
            match sig_var with Some v -> v | None -> "(* TODO: value *)"
          in
          pf ppf "@,%sA.%s t.ctx %s;" indent n v
      | _ -> pf ppf "@,%sA.%s t.ctx;" indent n)
    acts

let pp_enter_target ppf all_states all_choices ~action_types ~guard_types
    ~has_ctx ~sig_var ~indent tgt =
  match resolve_target all_states all_choices tgt with
  | Choice c ->
      let needs_val =
        match
          List.find_opt
            (fun (ch : Ast.def_choice) -> ch.name.data = c)
            all_choices
        with
        | Some ch -> choice_needs_value ~action_types ~guard_types ch
        | None -> false
      in
      if needs_val then
        let v = match sig_var with Some v -> v | None -> "(* TODO *)" in
        pf ppf "@,%senter_%s t %s" indent (snake_of_camel c) v
      else pf ppf "@,%senter_%s t" indent (snake_of_camel c)
  | Leaf leaf ->
      pp_action_list ppf ~action_types ~sig_var ~indent
        (leaf_entry_actions all_states leaf);
      let ctor = constructor_name leaf in
      if has_ctx then pf ppf "@,%s{ t with state = State %s }" indent ctor
      else pf ppf "@,%s{ state = State %s }" indent ctor

(* A typed action in a choice makes the choice take [v], so [sig_var] is
   always set when [acts] needs a value. *)
let pp_choice_body ppf all_states all_choices ~action_types ~guard_types
    ~has_ctx ~sig_var acts tgt =
  pp_action_list ppf ~action_types ~sig_var ~indent:"      " acts;
  pp_enter_target ppf all_states all_choices ~action_types ~guard_types ~has_ctx
    ~sig_var ~indent:"      " tgt

let pp_choice_fn ppf all_states all_choices ~action_types ~guard_types ~has_ctx
    ~needs_rec ~first (c : Ast.def_choice) =
  let name = snake_of_camel c.name.data in
  let keyword =
    if !first then (
      first := false;
      if needs_rec then "let rec" else "let")
    else "and"
  in
  let needs_val = choice_needs_value ~action_types ~guard_types c in
  if needs_val then pf ppf "@,@,  %s enter_%s t v =" keyword name
  else pf ppf "@,@,  %s enter_%s t =" keyword name;
  let sig_var = if needs_val then Some "v" else None in
  List.iter
    (fun cm ->
      match cm with
      | Ast.If (guard_opt, te) ->
          let tgt = target_name te.data.target in
          let acts = te.data.actions in
          (match guard_opt with
          | Some g ->
              if is_typed guard_types g.data then
                pf ppf "@,    if G.%s t.ctx v then (" (snake_of_camel g.data)
              else pf ppf "@,    if G.%s t.ctx then (" (snake_of_camel g.data)
          | None -> pf ppf "@,    (");
          pp_choice_body ppf all_states all_choices ~action_types ~guard_types
            ~has_ctx ~sig_var acts tgt;
          pf ppf ")"
      | Ast.Else te ->
          let tgt = target_name te.data.target in
          let acts = te.data.actions in
          pf ppf "@,    else (";
          pp_choice_body ppf all_states all_choices ~action_types ~guard_types
            ~has_ctx ~sig_var acts tgt;
          pf ppf ")")
    c.members

(* ── Step function ────────────────────────────────────────────────── *)

let pp_transition ppf all_states all_choices ~action_types ~guard_types ~has_ctx
    ~sig_var (tr : Ast.spec_state_transition) =
  match tr.action with
  | Ast.Transition te ->
      let tgt = target_name te.data.target in
      pp_action_list ppf ~action_types ~sig_var ~indent:"        "
        te.data.actions;
      pp_enter_target ppf all_states all_choices ~action_types ~guard_types
        ~has_ctx ~sig_var ~indent:"        " tgt
  | Ast.Do acts ->
      pp_action_list ppf ~action_types ~sig_var ~indent:"        " acts;
      pf ppf "@,        t"

let pp_guarded ppf all_states all_choices ~action_types ~guard_types ~has_ctx
    ~sig_var guarded unguarded =
  List.iteri
    (fun i (tr : Ast.spec_state_transition) ->
      let g = Option.get tr.guard in
      let kw = if i = 0 then "if" else "else if" in
      if is_typed guard_types g.data then
        let v =
          match sig_var with Some v -> v | None -> "(* TODO: value *)"
        in
        pf ppf "@,        %s G.%s t.ctx %s then begin" kw
          (snake_of_camel g.data) v
      else
        pf ppf "@,        %s G.%s t.ctx then begin" kw (snake_of_camel g.data);
      pp_transition ppf all_states all_choices ~action_types ~guard_types
        ~has_ctx ~sig_var tr;
      pf ppf "@,        end")
    guarded;
  match unguarded with
  | [ tr ] ->
      pf ppf "@,        else begin";
      pp_transition ppf all_states all_choices ~action_types ~guard_types
        ~has_ctx ~sig_var tr;
      pf ppf "@,        end"
  | _ -> pf ppf "@,        else t"

(** Whether some transition in [transitions] is triggered by signal [s]. *)
let handles transitions (s : Ast.def_signal) =
  List.exists
    (fun (tr : Ast.spec_state_transition) -> tr.signal.data = s.name.data)
    transitions

(** Emit the match case for signal [s] in the leaf state [leaf_ctor], whose
    transitions triggered by [s] are [matching]. *)
let pp_signal_case ppf all_states all_choices ~action_types ~guard_types
    ~has_ctx ~leaf_ctor ~exit_acts (s : Ast.def_signal) matching =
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
  pp_action_list ppf ~action_types ~sig_var ~indent:"        " exit_acts;
  let guarded, unguarded =
    List.partition (fun tr -> Option.is_some tr.Ast.guard) matching
  in
  if guarded <> [] then
    pp_guarded ppf all_states all_choices ~action_types ~guard_types ~has_ctx
      ~sig_var guarded unguarded
  else
    match unguarded with
    | [ tr ] ->
        pp_transition ppf all_states all_choices ~action_types ~guard_types
          ~has_ctx ~sig_var tr
    | _ -> ()

let pp_step_leaf ppf all_states all_choices signals ~action_types ~guard_types
    ~has_ctx (leaf : Ast.def_state) =
  let transitions = effective_transitions leaf all_states in
  let leaf_ctor = constructor_name leaf.name.data in
  let exit_acts = state_exit_actions leaf in
  List.iter
    (fun (s : Ast.def_signal) ->
      let matching =
        List.filter
          (fun (tr : Ast.spec_state_transition) -> tr.signal.data = s.name.data)
          transitions
      in
      if matching <> [] then
        pp_signal_case ppf all_states all_choices ~action_types ~guard_types
          ~has_ctx ~leaf_ctor ~exit_acts s matching)
    signals;
  let n_handled = List.length (List.filter (handles transitions) signals) in
  if n_handled > 0 && n_handled < List.length signals then
    pf ppf "@,    | State %s, _ -> t" leaf_ctor

let pp_step ppf leaves all_states all_choices signals ~action_types ~guard_types
    ~has_ctx =
  pf ppf "@,@,  let step t signal =";
  pf ppf "@,    match t.state, signal with";
  List.iter
    (pp_step_leaf ppf all_states all_choices signals ~action_types ~guard_types
       ~has_ctx)
    leaves;
  (* Only emit final catch-all if some leaf has no handled signals at all *)
  let needs_final_catchall =
    List.exists
      (fun (leaf : Ast.def_state) ->
        let trs = effective_transitions leaf all_states in
        not (List.exists (handles trs) signals))
      leaves
  in
  if needs_final_catchall then pf ppf "@,    | _ -> t"

(* ── Create function ──────────────────────────────────────────────── *)

let pp_init_actions ppf ~action_types init_acts =
  List.iter
    (fun (act : Ast.ident Ast.node) ->
      let n = snake_of_camel act.data in
      match List.assoc_opt act.data action_types with
      | Some true -> pf ppf "@,    ignore (A.%s ctx);" n
      | _ -> pf ppf "@,    A.%s ctx;" n)
    init_acts

let pp_create_init ppf (leaves : Ast.def_state list) all_states all_choices
    ~action_types ~mk_record init_acts tgt =
  let resolved, deeper_acts =
    resolve_target_with_actions all_states all_choices tgt
  in
  let all_acts = init_acts @ deeper_acts in
  match resolved with
  | Leaf leaf ->
      let entry_acts = leaf_entry_actions all_states leaf in
      pp_init_actions ppf ~action_types (all_acts @ entry_acts);
      pf ppf "@,    %s" (mk_record leaf)
  | Choice c ->
      let dummy =
        match leaves with
        | leaf :: _ -> constructor_name leaf.Ast.name.data
        | [] -> "assert false"
      in
      pp_init_actions ppf ~action_types all_acts;
      pf ppf "@,    let t = %s in" (mk_record dummy);
      pf ppf "@,    enter_%s t" (snake_of_camel c)

let pp_create ppf (leaves : Ast.def_state list) all_states all_choices ~has_ctx
    ~action_types initial =
  let ctx_param = if has_ctx then "ctx" else "()" in
  pf ppf "@,@,  let create %s =" ctx_param;
  let mk_record leaf =
    if has_ctx then Fmt.str "{ state = State %s; ctx }" (constructor_name leaf)
    else Fmt.str "{ state = State %s }" (constructor_name leaf)
  in
  match initial with
  | Some (init : Ast.spec_initial_transition) ->
      let tgt = target_name init.data.target in
      pp_create_init ppf leaves all_states all_choices ~action_types ~mk_record
        init.data.actions tgt
  | None -> (
      match leaves with
      | leaf :: _ -> pf ppf "@,    %s" (mk_record leaf.name.data)
      | [] -> pf ppf "@,    assert false")

(* ── Functor ──────────────────────────────────────────────────────── *)

let pp_functor ppf leaves all_states all_choices signals ~action_types
    ~guard_types ~has_actions ~has_guards initial =
  let a_param = if has_actions then " (A : ACTIONS)" else "" in
  let g_constraint =
    if has_guards && has_actions then " (G : GUARDS with type ctx = A.ctx)"
    else if has_guards then " (G : GUARDS)"
    else ""
  in
  let has_ctx = has_actions || has_guards in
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
  if has_ctx then
    let ctx_type = if has_actions then "A.ctx" else "G.ctx" in
    pf ppf "@,  type t = { state : any; ctx : %s }" ctx_type
  else pf ppf "@,  type t = { state : any }";
  pf ppf "@,@,  let state t = t.state";
  (* Choice enter functions *)
  let first = ref true in
  let needs_rec = choices_need_rec all_choices in
  List.iter
    (pp_choice_fn ppf all_states all_choices ~action_types ~guard_types ~has_ctx
       ~needs_rec ~first)
    all_choices;
  (* Step function *)
  if signals <> [] then
    pp_step ppf leaves all_states all_choices signals ~action_types ~guard_types
      ~has_ctx;
  (* Create function *)
  pp_create ppf leaves all_states all_choices ~has_ctx ~action_types initial;
  pf ppf "@,end"

(* ── Top-level entry point (state machines) ──────────────────────── *)

let pp ppf (sm : Ast.def_state_machine) =
  match sm.members with
  | None -> ()
  | Some members ->
      let name = sm.name.data in
      let actions = collect_actions members in
      let guards = collect_guards members in
      let signals = collect_signals members in
      let top_states = Check_env.collect_sm_states members in
      let top_choices = collect_choices members in
      let all_top_states = List.concat_map collect_all_states top_states in
      let leaves = List.concat_map collect_leaf_states top_states in
      let all_choices =
        top_choices @ collect_all_choices_of_states top_states
      in
      let initial = collect_initial members in
      let action_types =
        List.map
          (fun (a : Ast.def_action) -> (a.name.data, Option.is_some a.type_))
          actions
      in
      let guard_types =
        List.map
          (fun (g : Ast.def_guard) -> (g.name.data, Option.is_some g.type_))
          guards
      in
      let has_actions = actions <> [] in
      let has_guards = guards <> [] in
      pf ppf "@[<v>(* Generated by ofpp to-ml from state machine %s *)" name;
      pp_type_defs ppf members;
      pp_phantom_types ppf leaves;
      pp_state_gadt ppf leaves;
      pp_signal_type ppf signals;
      pp_actions_sig ppf actions;
      pp_guards_sig ppf guards;
      pp_functor ppf leaves all_top_states all_choices signals ~action_types
        ~guard_types ~has_actions ~has_guards initial;
      pf ppf "@]@."
