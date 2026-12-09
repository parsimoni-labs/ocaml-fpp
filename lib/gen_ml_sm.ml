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

(* A state machine to generate: its state tree, its leaf states and choices,
   the name of each, by qualified name, as a list of parts, and the actions and
   guards that take a value. *)
type sm = {
  names : Check_env.sm_names;
  leaves : (string * Ast.def_state Ast.node) list;
  choices : (string * Ast.def_choice Ast.node) list;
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
  sanitize_ident (String.concat "_" (List.map snake_of_camel (sm.leaf_parts q)))

let choice_fn sm q =
  "enter_" ^ String.concat "_" (List.map snake_of_camel (sm.choice_parts q))

let sm_of members =
  let actions = collect_actions members in
  let guards = collect_guards members in
  let names = Check_env.sm_names members in
  let leaves = Check_env.leaves names in
  let choices =
    List.filter_map
      (function
        | q, Check_env.Choice c -> Some (q, c) | _, Check_env.State _ -> None)
      (Check_env.nodes names)
  in
  let typed name type_ = (name, Option.is_some type_) in
  {
    names;
    leaves;
    choices;
    leaf_parts = name_parts (List.map fst leaves);
    choice_parts = name_parts (List.map fst choices);
    action_types =
      List.map (fun (a : Ast.def_action) -> typed a.name.data a.type_) actions;
    guard_types =
      List.map (fun (g : Ast.def_guard) -> typed g.name.data g.type_) guards;
    has_ctx = actions <> [] || guards <> [];
  }

(* The types that the generated module defines whatever the state machine. *)
let generated_types = [ "state"; "any"; "signal" ]

(* The type definitions of a state machine, by name. *)
let type_defs members =
  List.filter_map
    (fun (ann : Ast.state_machine_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_enum { name; _ }
      | Ast.Def_struct { name; _ }
      | Ast.Def_array { name; _ }
      | Ast.Def_alias_type { name; _ } ->
          Some (name : Ast.ident Ast.node)
      | _ -> None)
    members

(* An OCaml spelling of a state, a choice or a type of a state machine: what it
   is, where it is defined, and its spelling. *)
type spelling = string * Ast.ident Ast.node * string

let error ~sm (id : Ast.ident Ast.node) fmt =
  Fmt.kstr
    (fun msg ->
      {
        Check.severity = `Error;
        loc = id.loc;
        scope = [ (`State_machine, sm) ];
        msg;
      })
    fmt

(* The second of each two [spellings] that are the same, or that are one of
   [taken]. *)
let clashes ~sm ?(taken = []) kind (spellings : spelling list) =
  let seen = Hashtbl.create 16 in
  List.iter (fun n -> Hashtbl.replace seen n None) taken;
  List.filter_map
    (fun (what, id, n) ->
      match Hashtbl.find_opt seen n with
      | Some (Some first) ->
          Some
            (error ~sm id "%s and %s have the same OCaml %s %s" first what kind
               n)
      | Some None ->
          Some
            (error ~sm id
               "%s has the OCaml %s %s, which the generated module defines" what
               kind n)
      | None ->
          Hashtbl.replace seen n (Some what);
          None)
    spellings

let not_constructor ~sm ((what, id, n) : spelling) =
  match n.[0] with
  | 'A' .. 'Z' -> None
  | _ ->
      Some
        (error ~sm id "%s has no OCaml constructor: %s is not capitalised" what
           n)

let errors (def : Ast.def_state_machine) =
  match def.members with
  | None -> []
  | Some members ->
      let sm = sm_of members in
      let leaf f (q, (st : Ast.def_state Ast.node)) =
        (Fmt.str "state '%s'" q, st.data.name, f sm q)
      in
      let ctors = List.map (leaf leaf_ctor) sm.leaves in
      let types =
        List.map (leaf leaf_type) sm.leaves
        @ List.map
            (fun (id : Ast.ident Ast.node) ->
              (Fmt.str "type '%s'" id.data, id, sanitize_ident id.data))
            (type_defs members)
      in
      let fns =
        List.map
          (fun (q, (c : Ast.def_choice Ast.node)) ->
            (Fmt.str "choice '%s'" q, c.data.name, choice_fn sm q))
          sm.choices
      in
      let sm = def.name.data in
      List.filter_map (not_constructor ~sm) ctors
      @ clashes ~sm "constructor" ctors
      @ clashes ~sm ~taken:generated_types "type name" types
      @ clashes ~sm "function" fns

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

(* Where generated code runs: in [step], where the machine is [t], or in
   [create] and the choice functions, where only its context is, as [ctx]. *)
type site = Step | Ctx

let ctx_var = function Step -> "t.ctx" | Ctx -> "ctx"

(* The machine in the leaf state [q]. *)
let in_state sm site q =
  let ctor = leaf_ctor sm q in
  match site with
  | _ when not sm.has_ctx -> Fmt.str "{ state = State %s }" ctor
  | Step -> Fmt.str "{ t with state = State %s }" ctor
  | Ctx -> Fmt.str "{ state = State %s; ctx }" ctor

(* What the target [qi] of a transition in the state [scope] names. *)
let target sm ~scope qi =
  match Check_env.target_node sm.names ~scope qi with
  | Some n -> n
  | None -> unchecked "a target that names nothing"

(* Where entering [n] ends, with the states with substates that it passes
   through and their initial transitions. *)
let entered sm n =
  match Check_env.enter sm.names n with
  | Some e -> e
  | None -> unchecked "a target that enters no state"

(* [is_typed types name] is [true] when [types] marks the action or guard
   [name] as taking a value. *)
let is_typed types name =
  match List.assoc_opt name types with Some true -> true | _ -> false

(* The choices that the branches of the choice [q] enter. *)
let next_choices sm (q, (c : Ast.def_choice Ast.node)) =
  List.filter_map
    (fun (te : Ast.transition_expr Ast.node) ->
      match
        entered sm (target sm ~scope:(Check_env.scope_of q) te.data.target)
      with
      | _, (q', Check_env.Choice c') -> Some (q', c')
      | _, (_, Check_env.State _) -> None)
    (Check_env.choice_transitions c.data)

(* Whether a choice enters a choice, so that the choice functions need
   [let rec]. *)
let choices_need_rec sm =
  List.exists (fun c -> next_choices sm c <> []) sm.choices

(* Whether the choice [c], or a choice that it enters, uses a typed action or
   guard, so that its function takes the value of the signal. The other actions
   that a choice runs, those of the states that it exits and enters, take no
   value. *)
let choice_needs_value sm c =
  let rec go seen ((q, (c : Ast.def_choice Ast.node)) as n) =
    (not (List.mem q seen))
    && (is_typed sm.guard_types c.data.guard.data
       || List.exists
            (fun (act : Ast.ident Ast.node) ->
              is_typed sm.action_types act.data)
            (c.data.if_.data.actions @ c.data.else_.data.actions)
       || List.exists (go (q :: seen)) (next_choices sm n))
  in
  go [] c

let value what = function Some v -> v | None -> unchecked what

let pp_actions ppf sm ~site ~sig_var ~indent acts =
  List.iter
    (fun (act : Ast.ident Ast.node) ->
      let n = snake_of_camel act.data in
      if is_typed sm.action_types act.data then
        let v = value "a typed action without a value" sig_var in
        pf ppf "@,%sA.%s %s %s;" indent n (ctx_var site) v
      else pf ppf "@,%sA.%s %s;" indent n (ctx_var site))
    acts

(* The entry behaviour of [n]: the entry actions of each state with substates
   that it passes through, each followed by the actions of its initial
   transition, then the entry actions of the leaf state that it ends in, or the
   function of the choice. *)
let pp_enter ppf sm ~site ~sig_var ~indent n =
  let steps, final = entered sm n in
  pp_actions ppf sm ~site ~sig_var ~indent
    (List.concat_map
       (fun ( ((_, st) : _ * Ast.def_state Ast.node),
              (te : Ast.transition_expr Ast.node) ) ->
         Check_env.entry_actions st.data @ te.data.actions)
       steps);
  match final with
  | q, Check_env.Choice c ->
      if choice_needs_value sm (q, c) then
        let v = value "a choice that needs a value without one" sig_var in
        pf ppf "@,%s%s %s %s" indent (choice_fn sm q) (ctx_var site) v
      else pf ppf "@,%s%s %s" indent (choice_fn sm q) (ctx_var site)
  | q, Check_env.State leaf ->
      pp_actions ppf sm ~site ~sig_var ~indent
        (Check_env.entry_actions leaf.data);
      pf ppf "@,%s%s" indent (in_state sm site q)

(* The transition [te] from the leaf state or choice [source], written in the
   state [scope]: the exit actions of the states that it leaves, innermost
   first, its actions, the entry actions of the states that it enters around
   its target, outermost first, then the entry behaviour of its target. *)
let pp_external ppf sm ~site ~sig_var ~indent ~source ~scope
    (te : Ast.transition_expr Ast.node) =
  let ((q, _) as n) = target sm ~scope te.data.target in
  let exits, entries = Check_env.crossed sm.names ~source ~target:q in
  let actions f =
    List.concat_map (fun ((_, st) : _ * Ast.def_state Ast.node) -> f st.data)
  in
  pp_actions ppf sm ~site ~sig_var ~indent
    (actions Check_env.exit_actions exits
    @ te.data.actions
    @ actions Check_env.entry_actions entries);
  pp_enter ppf sm ~site ~sig_var ~indent n

(* A typed action in a choice makes the choice take [v], so [sig_var] is
   always set when its actions need a value. *)
let pp_choice_fn ppf sm ~needs_rec ~first
    ((q, (c : Ast.def_choice Ast.node)) as n) =
  let keyword =
    if !first then (
      first := false;
      if needs_rec then "let rec" else "let")
    else "and"
  in
  let needs_val = choice_needs_value sm n in
  if needs_val then pf ppf "@,@,  %s %s ctx v =" keyword (choice_fn sm q)
  else pf ppf "@,@,  %s %s ctx =" keyword (choice_fn sm q);
  let sig_var = if needs_val then Some "v" else None in
  let body te =
    pp_external ppf sm ~site:Ctx ~sig_var ~indent:"      " ~source:q
      ~scope:(Check_env.scope_of q) te;
    pf ppf ")"
  in
  let g = c.data.guard.data in
  if is_typed sm.guard_types g then
    pf ppf "@,    if G.%s ctx v then (" (snake_of_camel g)
  else pf ppf "@,    if G.%s ctx then (" (snake_of_camel g);
  body c.data.if_;
  pf ppf "@,    else (";
  body c.data.else_

(* The transition [tr] of the state [scope], from the leaf state [source]. *)
let pp_transition ppf sm ~sig_var ~source
    (scope, (tr : Ast.spec_state_transition)) =
  let indent = "        " in
  match tr.action with
  | Ast.Transition te ->
      pp_external ppf sm ~site:Step ~sig_var ~indent ~source ~scope te
  | Ast.Do acts ->
      pp_actions ppf sm ~site:Step ~sig_var ~indent acts;
      pf ppf "@,        t"

let pp_guarded ppf sm ~sig_var ~source guarded unguarded =
  List.iteri
    (fun i ((_, (tr : Ast.spec_state_transition)) as t) ->
      let g = Option.get tr.guard in
      let kw = if i = 0 then "if" else "else if" in
      if is_typed sm.guard_types g.data then
        let v = value "a typed guard without a value" sig_var in
        pf ppf "@,        %s G.%s t.ctx %s then begin" kw
          (snake_of_camel g.data) v
      else
        pf ppf "@,        %s G.%s t.ctx then begin" kw (snake_of_camel g.data);
      pp_transition ppf sm ~sig_var ~source t;
      pf ppf "@,        end")
    guarded;
  match unguarded with
  | [ t ] ->
      pf ppf "@,        else begin";
      pp_transition ppf sm ~sig_var ~source t;
      pf ppf "@,        end"
  | _ -> pf ppf "@,        else t"

(* Whether some transition in [transitions] is triggered by signal [s]. *)
let handles transitions (s : Ast.def_signal) =
  List.exists
    (fun (_, (tr : Ast.spec_state_transition)) -> tr.signal.data = s.name.data)
    transitions

(* Emit the match case for signal [s] in the leaf state [source], whose
   transitions triggered by [s] are [matching]. *)
let pp_signal_case ppf sm ~source (s : Ast.def_signal) matching =
  let sig_ctor = constructor_name s.name.data in
  let sig_var =
    match s.type_ with
    | None -> None
    | Some _ -> Some (sanitize_ident s.name.data)
  in
  let sig_pat =
    match sig_var with None -> sig_ctor | Some v -> Fmt.str "%s %s" sig_ctor v
  in
  pf ppf "@,    | State %s, %s ->" (leaf_ctor sm source) sig_pat;
  let guarded, unguarded =
    List.partition
      (fun (_, (tr : Ast.spec_state_transition)) -> Option.is_some tr.guard)
      matching
  in
  if guarded <> [] then pp_guarded ppf sm ~sig_var ~source guarded unguarded
  else
    match unguarded with
    | [ t ] -> pp_transition ppf sm ~sig_var ~source t
    | _ -> ()

let pp_step_leaf ppf sm signals (q, _) =
  let transitions = Check_env.transitions sm.names q in
  List.iter
    (fun (s : Ast.def_signal) ->
      let matching =
        List.filter
          (fun (_, (tr : Ast.spec_state_transition)) ->
            tr.signal.data = s.name.data)
          transitions
      in
      if matching <> [] then pp_signal_case ppf sm ~source:q s matching)
    signals;
  let n_handled = List.length (List.filter (handles transitions) signals) in
  if n_handled > 0 && n_handled < List.length signals then
    pf ppf "@,    | State %s, _ -> t" (leaf_ctor sm q)

let pp_step ppf sm signals =
  pf ppf "@,@,  let step t signal =";
  pf ppf "@,    match t.state, signal with";
  List.iter (pp_step_leaf ppf sm signals) sm.leaves;
  let needs_final_catchall =
    List.exists
      (fun (q, _) ->
        let trs = Check_env.transitions sm.names q in
        not (List.exists (handles trs) signals))
      sm.leaves
  in
  if needs_final_catchall then pf ppf "@,    | _ -> t"

(* The initial transition of the state machine: its actions, then the entry
   behaviour of its target. *)
let pp_create ppf sm initial =
  let ctx_param = if sm.has_ctx then "ctx" else "()" in
  pf ppf "@,@,  let create %s =" ctx_param;
  match initial with
  | None -> unchecked "no initial transition"
  | Some (te : Ast.transition_expr Ast.node) ->
      let indent = "    " in
      pp_actions ppf sm ~site:Ctx ~sig_var:None ~indent te.data.actions;
      pp_enter ppf sm ~site:Ctx ~sig_var:None ~indent
        (target sm ~scope:"" te.data.target)

let pp_functor ppf sm signals ~has_actions ~has_guards initial =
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
  let needs_rec = choices_need_rec sm in
  List.iter (pp_choice_fn ppf sm ~needs_rec ~first) sm.choices;
  if signals <> [] then pp_step ppf sm signals;
  pp_create ppf sm initial;
  pf ppf "@,end"

let pp ppf (def : Ast.def_state_machine) =
  match def.members with
  | None -> ()
  | Some members ->
      (match errors def with
      | [] -> ()
      | e :: _ -> Fmt.invalid_arg "Gen_ml.pp: %s" e.msg);
      let sm = sm_of members in
      let actions = collect_actions members in
      let guards = collect_guards members in
      let signals = collect_signals members in
      pf ppf "@[<v>(* Generated by ofpp to-ml from state machine %s *)"
        def.name.data;
      pp_type_defs ppf members;
      pp_phantom_types ppf sm sm.leaves;
      pp_state_gadt ppf sm sm.leaves;
      pp_signal_type ppf signals;
      pp_actions_sig ppf actions;
      pp_guards_sig ppf guards;
      pp_functor ppf sm signals ~has_actions:(actions <> [])
        ~has_guards:(guards <> [])
        (Check_env.initial_transition (Check_env.root sm.names));
      pf ppf "@]@."
