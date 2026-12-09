open Check_env

type name_kind = Action | Guard | Signal | State | Choice | Constant | Type

(* Spec: states and choices reside in the state name group, and each other
   kind of definition in its own. *)
let name_group = function Choice -> State | k -> k
let unannotated members = List.map Ast.unannotate members

(* The redefinitions among [defs], each a location, a kind and a name, after
   those of [seen]. *)
let redefinitions ~sm seen defs =
  List.filter_map
    (fun (loc, kind, (id : Ast.ident Ast.node)) ->
      let key = (name_group kind, id.data) in
      match Hashtbl.find_opt seen key with
      | Some (prev_loc : Ast.loc) ->
          Some
            (errorf ~scope:sm loc
               "redefinition of symbol '%s' (previous definition at %a)" id.data
               Ast.pp_loc prev_loc)
      | None ->
          Hashtbl.replace seen key loc;
          None)
    defs

let state_def (n : Ast.state_member Ast.node) =
  match n.data with
  | Ast.Def_state s -> Some (n.loc, State, s.name)
  | Ast.Def_choice c -> Some (n.loc, Choice, c.name)
  | _ -> None

(* A state machine defines the enum [State] of its states, as a type and as a
   value. *)
let duplicate_names ~sm ~sm_loc members =
  let seen = Hashtbl.create 16 in
  Hashtbl.replace seen (Type, "State") sm_loc;
  Hashtbl.replace seen (Constant, "State") sm_loc;
  redefinitions ~sm seen
    (List.filter_map
       (fun (n : Ast.state_machine_member Ast.node) ->
         let def kind name = Some (n.loc, kind, name) in
         match n.data with
         | Ast.Def_action a -> def Action a.name
         | Ast.Def_guard g -> def Guard g.name
         | Ast.Def_signal s -> def Signal s.name
         | Ast.Def_state s -> def State s.name
         | Ast.Def_choice c -> def Choice c.name
         | Ast.Def_constant c -> def Constant c.name
         | Ast.Def_abs_type t -> def Type t.name
         | Ast.Def_alias_type t -> def Type t.name
         | Ast.Def_array a -> def Type a.name
         | Ast.Def_enum e -> def Type e.name
         | Ast.Def_struct s -> def Type s.name
         | _ -> None)
       (unannotated members))

let state_duplicate_names ~sm names =
  List.concat_map
    (function
      | _, Check_env.State st ->
          redefinitions ~sm (Hashtbl.create 8)
            (List.filter_map state_def (unannotated st.data.members))
      | _, Check_env.Choice _ -> [])
    (nodes names)

let count_initials members =
  List.length
    (List.filter
       (fun (n : Ast.state_member Ast.node) ->
         match n.data with Ast.Initial _ -> true | _ -> false)
       members)

(* Spec: a state machine, and each state with substates, has exactly one
   initial transition. The error is at the state machine or the state. *)
let initial_count ~sm ~loc ~what ~missing count =
  match count with
  | 0 -> [ error ~scope:sm loc missing ]
  | 1 -> []
  | n ->
      [
        errorf ~scope:sm loc
          "%s has %d initial transitions; only one is allowed" what n;
      ]

let validate_initials ~sm ~sm_loc names =
  initial_count ~sm ~loc:sm_loc ~what:"state machine"
    ~missing:"state machine must have initial transition"
    (count_initials (root names))
  @ List.concat_map
      (function
        | _, Check_env.State st when state_has_substates st.data ->
            let what = Fmt.str "state '%s'" st.data.name.data in
            initial_count ~sm ~loc:st.loc ~what
              ~missing:(what ^ " with substates must have initial transition")
              (count_initials (unannotated st.data.members))
        | _ -> [])
      (nodes names)

let verify_target ~sm env ~scope (qi : Ast.qual_ident Ast.node) =
  match target_node env.names ~scope qi with
  | Some _ -> []
  | None ->
      [
        errorf ~scope:sm qi.loc "undefined state or choice '%s'"
          (target_name qi);
      ]

(* The hint for an undefined [name] of kind [expected]: the other kind that
   [name] has in [env], inside [scope], when there is exactly one. *)
let hint_kind env ~scope name ~expected =
  let node = resolve_name env.names ~scope name in
  let kinds =
    [
      ("action", SMap.mem name env.actions);
      ("guard", SMap.mem name env.guards);
      ("signal", SMap.mem name env.signals);
      ("state", match node with Some (_, State _) -> true | _ -> false);
      ("choice", match node with Some (_, Choice _) -> true | _ -> false);
    ]
  in
  let candidates =
    List.filter_map
      (fun (kind, defined) ->
        if defined && kind <> expected then Some kind else None)
      kinds
  in
  match candidates with
  | [ kind ] ->
      Fmt.str " (%s %s '%s' exists)" (Check_tu_env.article kind) kind name
  | _ -> ""

(* The error of the use of [id] as a [kind], whose definitions are [defined],
   if it is not one. *)
let verify_name ~sm env ~scope kind defined (id : Ast.ident Ast.node) =
  if SMap.mem id.data defined then []
  else
    let hint = hint_kind env ~scope id.data ~expected:kind in
    [ errorf ~scope:sm id.loc "undefined %s '%s'%s" kind id.data hint ]

let verify_action ~sm env ~scope =
  verify_name ~sm env ~scope "action" env.actions

let verify_guard ~sm env ~scope = verify_name ~sm env ~scope "guard" env.guards

let verify_signal ~sm env ~scope =
  verify_name ~sm env ~scope "signal" env.signals

let verify_trans_expr ~sm env ~scope (te : Ast.transition_expr) =
  List.concat_map (verify_action ~sm env ~scope) te.actions
  @ verify_target ~sm env ~scope te.target

let undef_refs ~sm env =
  List.concat_map
    (fun (scope, (n : Ast.state_member Ast.node)) ->
      let actions = List.concat_map (verify_action ~sm env ~scope) in
      let trans_expr = verify_trans_expr ~sm env ~scope in
      match n.data with
      | Ast.Initial te -> trans_expr te.data
      | Ast.Transition tr -> (
          verify_signal ~sm env ~scope tr.signal
          @ Option.fold ~none:[] ~some:(verify_guard ~sm env ~scope) tr.guard
          @
          match tr.action with
          | Ast.Transition te -> trans_expr te.data
          | Ast.Do a -> actions a)
      | Ast.Entry a | Ast.Exit a -> actions a
      | Ast.Def_choice c ->
          verify_guard ~sm env ~scope c.guard
          @ trans_expr c.if_.data @ trans_expr c.else_.data
      | Ast.Def_state _ | Ast.Include _ -> [])
    (members env.names)

let dup_signal_trans ~sm (st : Ast.def_state) =
  let seen = Hashtbl.create 8 in
  let diags = ref [] in
  List.iter
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Transition tr -> (
          let sig_name = tr.signal.data in
          match Hashtbl.find_opt seen sig_name with
          | Some (prev_loc : Ast.loc) ->
              diags :=
                error ~scope:sm tr.signal.loc
                  (Fmt.str
                     "duplicate transition on signal '%s' in state '%s' (first \
                      at %a)"
                     sig_name st.name.data Ast.pp_loc prev_loc)
                :: !diags
          | None -> Hashtbl.replace seen sig_name tr.signal.loc)
      | _ -> ())
    st.members;
  List.rev !diags

let collect_dup_signals ~sm names =
  List.concat_map
    (function
      | _, Check_env.State st -> dup_signal_trans ~sm st.data
      | _, Check_env.Choice _ -> [])
    (nodes names)

(* The states and choices that no transition targets, each at the definition
   that its name means. *)
let unreachable ~sm names =
  let reached = Hashtbl.create 16 in
  let reach ~scope (te : Ast.transition_expr Ast.node) =
    match target_node names ~scope te.data.target with
    | Some (q, _) -> Hashtbl.replace reached q ()
    | None -> ()
  in
  List.iter
    (fun (scope, (n : Ast.state_member Ast.node)) ->
      match n.data with
      | Ast.Initial te | Ast.Transition { action = Ast.Transition te; _ } ->
          reach ~scope te
      | Ast.Def_choice c -> List.iter (reach ~scope) (choice_transitions c)
      | _ -> ())
    (members names);
  List.filter_map
    (fun (q, node) ->
      let means =
        match find names q with Some n -> n == node | None -> false
      in
      if Hashtbl.mem reached q || not means then None
      else
        match node with
        | Check_env.State st ->
            Some
              (errorf ~scope:sm st.loc "unreachable state '%s'"
                 st.data.name.data)
        | Check_env.Choice c ->
            Some
              (errorf ~scope:sm c.loc "unreachable choice '%s'" c.data.name.data))
    (nodes names)

(* The choices are visited in source order, and a cycle is reported once, at
   the first of its choices that the visit reaches. *)
let choice_cycles ~sm names =
  let visited = Hashtbl.create 16 in
  let in_stack = Hashtbl.create 16 in
  let diags = ref [] in
  let reported = Hashtbl.create 4 in
  let rec dfs q (c : Ast.def_choice Ast.node) =
    if Hashtbl.mem in_stack q then (
      if not (Hashtbl.mem reported q) then
        diags :=
          error ~scope:sm c.loc
            (Fmt.str "choice '%s' is part of a cycle" c.data.name.data)
          :: !diags;
      Hashtbl.replace reported q ())
    else if not (Hashtbl.mem visited q) then (
      Hashtbl.replace visited q true;
      Hashtbl.replace in_stack q true;
      List.iter
        (fun (te : Ast.transition_expr Ast.node) ->
          match target_node names ~scope:(scope_of q) te.data.target with
          | Some (q, Choice c) -> dfs q c
          | _ -> ())
        (choice_transitions c.data);
      Hashtbl.remove in_stack q)
  in
  List.iter
    (function q, Check_env.Choice c -> dfs q c | _, Check_env.State _ -> ())
    (nodes names);
  List.rev !diags

(* The types of the actions, guards and signals; the definitions of the state
   machine are checked as those of any scope. *)
let undef_type_refs ~sm ~tu_env members =
  let check = Check_tu_env.(opt (check_type_name ~scope:sm tu_env)) in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_action { type_; _ }
      | Ast.Def_guard { type_; _ }
      | Ast.Def_signal { type_; _ } ->
          check type_
      | _ -> [])
    members

(* Spec: the initial transition of a state machine or a state, and each choice
   that it reaches, targets a member of that state machine or state. *)
let initial_scope ~sm names ~scope ~what members =
  List.concat_map
    (fun (n : Ast.state_member Ast.node) ->
      match n.data with
      | Ast.Initial te ->
          List.concat_map
            (fun ((qi : Ast.qual_ident Ast.node), resolved) ->
              if is_qualified_target qi then
                [
                  errorf ~scope:sm n.loc
                    "initial transition of %s may not target substate '%s'" what
                    (target_name qi);
                ]
              else
                match resolved with
                | Some (q, _) when scope_of q = scope -> []
                | _ ->
                    [
                      errorf ~scope:sm n.loc
                        "initial transition of %s must target a state or \
                         choice defined in the same scope (target '%s' is not \
                         local)"
                        what (target_name qi);
                    ])
            (reach names ~scope te.data.target)
      | _ -> [])
    members

let initial_scopes ~sm names =
  initial_scope ~sm names ~scope:"" ~what:"state machine" (root names)
  @ List.concat_map
      (function
        | q, Check_env.State st ->
            initial_scope ~sm names ~scope:q
              ~what:(Fmt.str "state '%s'" st.data.name.data)
              (unannotated st.data.members)
        | _, Check_env.Choice _ -> [])
      (nodes names)

let equal_expr (a : Ast.expr Ast.node) (b : Ast.expr Ast.node) =
  match (a.data, b.data) with
  | Ast.Literal a, Ast.Literal b -> a = b
  | _ -> true (* the values are not known here *)

(* Equality up to source locations. *)
let equal_type_name (a : Ast.type_name) (b : Ast.type_name) =
  match (a, b) with
  | Ast.Qual a, Ast.Qual b ->
      Ast.string_of_qual_ident a.data = Ast.string_of_qual_ident b.data
  | Ast.String a, Ast.String b -> Option.equal equal_expr a b
  | _ -> a = b

(* [same_type ~tu_env a b] is [true] if [a] and [b] name one type of the
   translation unit [tu_env], whatever their spelling. *)
let same_type ~tu_env (a : Ast.type_name) (b : Ast.type_name) =
  let full_name (qi : Ast.qual_ident Ast.node) =
    match Check_tu_env.symbol `Type tu_env qi.data with
    | Some ({ def = Type_def _; _ } as s) -> Check_tu_env.full_name s
    | _ -> Ast.string_of_qual_ident qi.data
  in
  match (a, b) with
  | Ast.Qual a, Ast.Qual b -> String.equal (full_name a) (full_name b)
  | _ -> equal_type_name a b

(* Whether data of type [a] can be passed where [b] is expected, as fpp-check
   decides it for state machines: [a] and [b] are the same type or, once
   aliases are followed, two string types or two numeric types where [b]
   widens [a]. An alias is not the type that it names. *)
let converts ~tu_env a b =
  same_type ~tu_env a b
  ||
  match
    (Check_tu_env.resolve_alias tu_env a, Check_tu_env.resolve_alias tu_env b)
  with
  | Ast.String _, Ast.String _ -> true
  | a, b -> (
      match (Check_tu_env.numeric a, Check_tu_env.numeric b) with
      | Some (ka, wa), Some (kb, wb) -> ka = kb && wa <= wb
      | _ -> false)

(* The type of the data that reaches a choice. *)
type incoming = Untyped | Typed of Ast.type_name

(* [join_incoming ~tu_env ~clash previous incoming] is the type of a choice
   that [incoming] reaches, and that [previous] reached before. [clash a b] is
   called when the types [a] and [b] cannot be joined, and the result is then
   [a]. *)
let join_incoming ~tu_env ~clash previous incoming =
  match (previous, incoming) with
  | None, t -> t
  | Some Untyped, _ | _, Untyped -> Untyped
  | Some (Typed a), Typed b ->
      if converts ~tu_env b a then Typed a
      else if converts ~tu_env a b then Typed b
      else (
        clash a b;
        Typed a)

let equal_incoming previous joined =
  match (previous, joined) with
  | Some Untyped, Untyped -> true
  | Some (Typed a), Typed b -> equal_type_name a b
  | _ -> false

(* Type of each choice that is reached, by qualified name, and the pairs of
   types that cannot be joined. One transition without data is enough to make a
   choice untyped. *)
let choice_types ~tu_env env =
  let types : (string, incoming) Hashtbl.t = Hashtbl.create 16 in
  let clashes = ref [] in
  let rec reach ~scope incoming (te : Ast.transition_expr Ast.node) =
    match target_node env.names ~scope te.data.target with
    | Some (name, Choice c) ->
        let previous = Hashtbl.find_opt types name in
        let clash a b =
          if not (List.exists (fun (c', _, _) -> c' == c) !clashes) then
            clashes := (c, a, b) :: !clashes
        in
        let joined = join_incoming ~tu_env ~clash previous incoming in
        let same = equal_incoming previous joined in
        if not same then (
          Hashtbl.replace types name joined;
          List.iter
            (reach ~scope:(scope_of name) joined)
            (choice_transitions c.data))
    | _ -> ()
  in
  List.iter
    (fun (scope, (n : Ast.state_member Ast.node)) ->
      match n.data with
      | Ast.Initial te -> reach ~scope Untyped te
      | Ast.Transition { signal; action = Transition te; _ } ->
          let incoming =
            match SMap.find_opt signal.data env.signal_types with
            | Some (Some t) -> Typed t.data
            | _ -> Untyped
          in
          reach ~scope incoming te
      | _ -> ())
    (members env.names);
  (types, List.rev !clashes)

(* The errors of the action or guard [id], of kind [what], whose types are
   [types], used where the data has the type [context_type], if any. *)
let verify_type ~sm ~tu_env ~context_type what types (id : Ast.ident Ast.node) =
  match SMap.find_opt id.data types with
  | Some (Some (t : Ast.type_name Ast.node)) -> (
      match context_type with
      | None ->
          [
            errorf ~scope:sm id.loc "typed %s '%s' (%a) used in untyped context"
              what id.data Check_tu_env.pp_type_name t.data;
          ]
      | Some ctx ->
          if converts ~tu_env ctx t.data then []
          else
            [
              errorf ~scope:sm id.loc
                "%s '%s' type %a does not match context type %a" what id.data
                Check_tu_env.pp_type_name t.data Check_tu_env.pp_type_name ctx;
            ])
  | _ -> []

let verify_action_type ~sm ~tu_env env ~context_type actions =
  List.concat_map
    (verify_type ~sm ~tu_env ~context_type "action" env.action_types)
    actions

let verify_guard_type ~sm ~tu_env env ~context_type guard =
  Option.fold ~none:[]
    ~some:(verify_type ~sm ~tu_env ~context_type "guard" env.guard_types)
    guard

let check_choice_typed ~sm ~tu_env env ~context_type (c : Ast.def_choice) =
  verify_guard_type ~sm ~tu_env env ~context_type (Some c.guard)
  @ verify_action_type ~sm ~tu_env env ~context_type c.if_.data.actions
  @ verify_action_type ~sm ~tu_env env ~context_type c.else_.data.actions

(* The guard and actions of a transition take the type of its signal. *)
let check_transition_typed ~sm ~tu_env env (tr : Ast.spec_state_transition) =
  let sig_type =
    match SMap.find_opt tr.signal.data env.signal_types with
    | Some opt -> Option.map (fun n -> n.Ast.data) opt
    | None -> None
  in
  let guard_diags =
    verify_guard_type ~sm ~tu_env env ~context_type:sig_type tr.guard
  in
  let action_diags =
    match tr.action with
    | Ast.Transition te ->
        verify_action_type ~sm ~tu_env env ~context_type:sig_type
          te.data.actions
    | Ast.Do actions ->
        verify_action_type ~sm ~tu_env env ~context_type:sig_type actions
  in
  guard_diags @ action_diags

(* Entry and exit actions run without data. *)
let check_entry_exit_typed ~sm ~tu_env env actions =
  verify_action_type ~sm ~tu_env env ~context_type:None actions

let typed_element_checks ~sm ~tu_env env =
  let types, clashes = choice_types ~tu_env env in
  let choice_diags =
    List.map
      (fun ((c : Ast.def_choice Ast.node), a, b) ->
        errorf ~scope:sm c.loc "incompatible types at choice '%s': %a vs %a"
          c.data.name.data Check_tu_env.pp_type_name a Check_tu_env.pp_type_name
          b)
      clashes
  in
  choice_diags
  @ List.concat_map
      (fun (scope, (n : Ast.state_member Ast.node)) ->
        match n.data with
        | Ast.Initial te ->
            verify_action_type ~sm ~tu_env env ~context_type:None
              te.data.actions
        | Ast.Entry actions | Ast.Exit actions ->
            check_entry_exit_typed ~sm ~tu_env env actions
        | Ast.Transition tr -> check_transition_typed ~sm ~tu_env env tr
        | Ast.Def_choice c ->
            let context_type =
              match Hashtbl.find_opt types (qualify_name scope c.name.data) with
              | Some (Typed t) -> Some t
              | Some Untyped | None -> None
            in
            check_choice_typed ~sm ~tu_env env ~context_type c
        | Ast.Def_state _ | Ast.Include _ -> [])
      (members env.names)

let run ~sm ~sm_loc ~tu_env env members =
  let names = env.names in
  duplicate_names ~sm ~sm_loc members
  @ state_duplicate_names ~sm names
  @ validate_initials ~sm ~sm_loc names
  @ undef_refs ~sm env
  @ collect_dup_signals ~sm names
  @ unreachable ~sm names @ choice_cycles ~sm names
  @ undef_type_refs ~sm ~tu_env members
  @ initial_scopes ~sm names
  @ typed_element_checks ~sm ~tu_env env
