(** Core error-level checks for state machines.

    These checks detect semantic errors that must be fixed: name redefinition,
    missing or duplicate initial transitions, undefined references, unreachable
    states, choice cycles, type mismatches, and scope violations. *)

open Check_env

(* ── Name resolution ────────────────────────────────────────────────── *)

type name_kind = Action | Guard | Signal | State | Choice | Constant | Type

let string_of_kind = function
  | Action -> "action"
  | Guard -> "guard"
  | Signal -> "signal"
  | State -> "state"
  | Choice -> "choice"
  | Constant -> "constant"
  | Type -> "type"

let duplicate_names ~sm_name members =
  let seen = Hashtbl.create 16 in
  let diags = ref [] in
  let add kind (id : Ast.ident Ast.node) =
    let key = (string_of_kind kind, id.data) in
    match Hashtbl.find_opt seen key with
    | Some (prev_loc : Ast.loc) ->
        diags :=
          error ~sm_name id.loc
            (Fmt.str "duplicate %s '%s' (first defined at %s:%d:%d)"
               (string_of_kind kind) id.data prev_loc.Ast.file prev_loc.line
               prev_loc.col)
          :: !diags
    | None -> Hashtbl.replace seen key id.loc
  in
  List.iter
    (fun ann ->
      match Ast.unannotate ann with
      | { Ast.data = Ast.Def_action a; _ } -> add Action a.name
      | { data = Ast.Def_guard g; _ } -> add Guard g.name
      | { data = Ast.Def_signal s; _ } -> add Signal s.name
      | { data = Ast.Def_state s; _ } -> add State s.name
      | { data = Ast.Def_choice c; _ } -> add Choice c.name
      | { data = Ast.Def_constant c; _ } -> add Constant c.name
      | { data = Ast.Def_abs_type t; _ } -> add Type t.name
      | { data = Ast.Def_alias_type t; _ } -> add Type t.name
      | { data = Ast.Def_array a; _ } -> add Type a.name
      | { data = Ast.Def_enum e; _ } -> add Type e.name
      | { data = Ast.Def_struct s; _ } -> add Type s.name
      | _ -> ())
    members;
  List.rev !diags

let rec state_duplicate_names ~sm_name (st : Ast.def_state) =
  let seen = Hashtbl.create 8 in
  let diags = ref [] in
  let add kind (id : Ast.ident Ast.node) =
    let key = (string_of_kind kind, id.data) in
    match Hashtbl.find_opt seen key with
    | Some (prev_loc : Ast.loc) ->
        diags :=
          error ~sm_name id.loc
            (Fmt.str "duplicate %s '%s' (first defined at %s:%d:%d)"
               (string_of_kind kind) id.data prev_loc.Ast.file prev_loc.line
               prev_loc.col)
          :: !diags
    | None -> Hashtbl.replace seen key id.loc
  in
  List.iter
    (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
      match Ast.unannotate ann with
      | { Ast.data = Ast.Def_state s; _ } -> add State s.name
      | { data = Ast.Def_choice c; _ } -> add Choice c.name
      | _ -> ())
    st.members;
  let nested =
    List.concat_map
      (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
        match Ast.unannotate ann with
        | { Ast.data = Ast.Def_state s; _ } -> state_duplicate_names ~sm_name s
        | _ -> [])
      st.members
  in
  List.rev !diags @ nested

(* ── Structural validation ──────────────────────────────────────────── *)

let validate_sm_initial ~sm_name ~sm_loc members =
  let initials =
    List.filter_map
      (fun ann ->
        match Ast.unannotate ann with
        | { Ast.data = Ast.Initial _; loc; _ } -> Some loc
        | _ -> None)
      members
  in
  let diags = ref [] in
  (match initials with
  | [] ->
      let loc =
        match members with
        | ann :: _ -> (Ast.unannotate ann).Ast.loc
        | [] -> sm_loc
      in
      diags :=
        error ~sm_name loc "state machine has no initial transition" :: !diags
  | [ _ ] -> ()
  | _ :: rest ->
      List.iter
        (fun loc ->
          diags :=
            error ~sm_name loc "state machine has multiple initial transitions"
            :: !diags)
        rest);
  List.rev !diags

let rec validate_state_initial ~sm_name (st : Ast.def_state) =
  let has_substates =
    List.exists
      (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_state _ -> true
        | _ -> false)
      st.members
  in
  let initials =
    List.filter_map
      (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Initial _ -> Some (Ast.unannotate ann).Ast.loc
        | _ -> None)
      st.members
  in
  let diags = ref [] in
  (if has_substates then
     match initials with
     | [] ->
         diags :=
           error ~sm_name st.name.loc
             (Fmt.str "state '%s' has substates but no initial transition"
                st.name.data)
           :: !diags
     | [ _ ] -> ()
     | _ :: rest ->
         List.iter
           (fun loc ->
             diags :=
               error ~sm_name loc
                 (Fmt.str "state '%s' has multiple initial transitions"
                    st.name.data)
               :: !diags)
           rest);
  let nested =
    List.concat_map
      (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_state s -> validate_state_initial ~sm_name s
        | _ -> [])
      st.members
  in
  List.rev !diags @ nested

(* ── Undefined reference detection ──────────────────────────────────── *)

let resolve_target env (qi : Ast.qual_ident Ast.node) =
  let name =
    match qi.data with
    | Ast.Unqualified id -> id.data
    | Ast.Qualified (q, _) -> (
        match q.data with
        | Ast.Unqualified id -> id.data
        | Ast.Qualified _ ->
            let ids = Ast.list_of_qual_ident qi.data in
            (List.hd ids).data)
  in
  SMap.mem name env.states || SMap.mem name env.choices

let verify_target ~sm_name env (qi : Ast.qual_ident Ast.node) =
  if resolve_target env qi then []
  else
    let name = Ast.string_of_qual_ident qi.data in
    [ error ~sm_name qi.loc (Fmt.str "undefined state or choice '%s'" name) ]

let indefinite_article word =
  match word.[0] with 'a' | 'e' | 'i' | 'o' | 'u' -> "an" | _ -> "a"

(** Suggest what kind an undefined name actually is, if it exists in a different
    namespace. *)
let hint_kind env name ~expected =
  let kinds =
    [
      ("action", SMap.mem name env.actions);
      ("guard", SMap.mem name env.guards);
      ("signal", SMap.mem name env.signals);
      ("state", SMap.mem name env.states);
      ("choice", SMap.mem name env.choices);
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
      Fmt.str " (%s %s '%s' exists)" (indefinite_article kind) kind name
  | _ -> ""

let verify_action ~sm_name env (id : Ast.ident Ast.node) =
  if SMap.mem id.data env.actions then []
  else
    let hint = hint_kind env id.data ~expected:"action" in
    [ error ~sm_name id.loc (Fmt.str "undefined action '%s'%s" id.data hint) ]

let verify_guard ~sm_name env (id : Ast.ident Ast.node) =
  if SMap.mem id.data env.guards then []
  else
    let hint = hint_kind env id.data ~expected:"guard" in
    [ error ~sm_name id.loc (Fmt.str "undefined guard '%s'%s" id.data hint) ]

let verify_signal ~sm_name env (id : Ast.ident Ast.node) =
  if SMap.mem id.data env.signals then []
  else
    let hint = hint_kind env id.data ~expected:"signal" in
    [ error ~sm_name id.loc (Fmt.str "undefined signal '%s'%s" id.data hint) ]

let verify_trans_expr ~sm_name env (te : Ast.transition_expr) =
  List.concat_map (verify_action ~sm_name env) te.actions
  @ verify_target ~sm_name env te.target

let verify_choice_members ~sm_name env (c : Ast.def_choice) =
  List.concat_map
    (fun cm ->
      match cm with
      | Ast.If (guard_opt, te) ->
          (match guard_opt with
            | Some g -> verify_guard ~sm_name env g
            | None -> [])
          @ verify_trans_expr ~sm_name env te.data
      | Ast.Else te -> verify_trans_expr ~sm_name env te.data)
    c.members

let verify_transition_or_do ~sm_name env : Ast.transition_or_do -> _ = function
  | Ast.Transition te -> verify_trans_expr ~sm_name env te.data
  | Ast.Do actions -> List.concat_map (verify_action ~sm_name env) actions

let rec state_undef_refs ~sm_name parent_env (st : Ast.def_state) =
  let env = build_state_env st parent_env in
  List.concat_map
    (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Initial te -> verify_trans_expr ~sm_name env te.data
      | Ast.Transition tr ->
          verify_signal ~sm_name env tr.signal
          @ (match tr.guard with
            | Some g -> verify_guard ~sm_name env g
            | None -> [])
          @ verify_transition_or_do ~sm_name env tr.action
      | Ast.Entry actions ->
          List.concat_map (verify_action ~sm_name env) actions
      | Ast.Exit actions -> List.concat_map (verify_action ~sm_name env) actions
      | Ast.Def_choice c -> verify_choice_members ~sm_name env c
      | Ast.Def_state sub -> state_undef_refs ~sm_name env sub
      | _ -> [])
    st.members

let sm_undef_refs ~sm_name env members =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Initial te -> verify_trans_expr ~sm_name env te.data
      | Ast.Def_choice c -> verify_choice_members ~sm_name env c
      | Ast.Def_state st -> state_undef_refs ~sm_name env st
      | _ -> [])
    members

(* ── Duplicate signal transitions ───────────────────────────────────── *)

let dup_signal_trans ~sm_name (st : Ast.def_state) =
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
                error ~sm_name tr.signal.loc
                  (Fmt.str
                     "duplicate transition on signal '%s' in state '%s' (first \
                      at %s:%d:%d)"
                     sig_name st.name.data prev_loc.Ast.file prev_loc.line
                     prev_loc.col)
                :: !diags
          | None -> Hashtbl.replace seen sig_name tr.signal.loc)
      | _ -> ())
    st.members;
  List.rev !diags

let rec collect_dup_signals_nested ~sm_name (st : Ast.def_state) =
  List.concat_map
    (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_state sub ->
          dup_signal_trans ~sm_name sub
          @ collect_dup_signals_nested ~sm_name sub
      | _ -> [])
    st.members

let collect_dup_signals ~sm_name members =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_state st ->
          dup_signal_trans ~sm_name st @ collect_dup_signals_nested ~sm_name st
      | _ -> [])
    members

(* ── Reachability analysis ──────────────────────────────────────────── *)

let collect_all_targets members =
  let states = Hashtbl.create 16 in
  let choices = Hashtbl.create 16 in
  let rec from_state_members (st : Ast.def_state) =
    List.iter
      (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_state s ->
            Hashtbl.replace states s.name.data s.name.loc;
            from_state_members s
        | Ast.Def_choice c -> Hashtbl.replace choices c.name.data c.name.loc
        | _ -> ())
      st.members
  in
  let from_sm_members ms =
    List.iter
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_state s ->
            Hashtbl.replace states s.name.data s.name.loc;
            from_state_members s
        | Ast.Def_choice c -> Hashtbl.replace choices c.name.data c.name.loc
        | _ -> ())
      ms
  in
  from_sm_members members;
  (states, choices)

let collect_reachable_targets members =
  let visited = Hashtbl.create 16 in
  let add_target (qi : Ast.qual_ident Ast.node) =
    let name =
      match qi.data with
      | Ast.Unqualified id -> id.data
      | Ast.Qualified _ -> Ast.string_of_qual_ident qi.data
    in
    Hashtbl.replace visited name true
  in
  let visit_trans_expr (te : Ast.transition_expr) = add_target te.target in
  let visit_choice (c : Ast.def_choice) =
    List.iter
      (function
        | Ast.If (_, te) -> visit_trans_expr te.data
        | Ast.Else te -> visit_trans_expr te.data)
      c.members
  in
  let rec visit_state (st : Ast.def_state) =
    List.iter
      (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Initial te -> visit_trans_expr te.data
        | Ast.Transition tr -> (
            match tr.action with
            | Ast.Transition te -> visit_trans_expr te.data
            | Ast.Do _ -> ())
        | Ast.Def_choice c -> visit_choice c
        | Ast.Def_state sub -> visit_state sub
        | _ -> ())
      st.members
  in
  let visit_sm_members ms =
    List.iter
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Initial te -> visit_trans_expr te.data
        | Ast.Def_choice c -> visit_choice c
        | Ast.Def_state st -> visit_state st
        | _ -> ())
      ms
  in
  visit_sm_members members;
  visited

let unreachable ~sm_name members =
  let all_states, all_choices = collect_all_targets members in
  let reachable = collect_reachable_targets members in
  let diags = ref [] in
  Hashtbl.iter
    (fun name loc ->
      if not (Hashtbl.mem reachable name) then
        diags :=
          error ~sm_name loc (Fmt.str "unreachable state '%s'" name) :: !diags)
    all_states;
  Hashtbl.iter
    (fun name loc ->
      if not (Hashtbl.mem reachable name) then
        diags :=
          error ~sm_name loc (Fmt.str "unreachable choice '%s'" name) :: !diags)
    all_choices;
  !diags

(* ── Choice cycle detection ─────────────────────────────────────────── *)

let choice_cycles ~sm_name members =
  let names = sm_names members in
  let visited = Hashtbl.create 16 in
  let in_stack = Hashtbl.create 16 in
  let diags = ref [] in
  let rec dfs name scope (c : Ast.def_choice) =
    if Hashtbl.mem in_stack name then
      diags :=
        error ~sm_name c.name.loc
          (Fmt.str "choice '%s' is part of a cycle" c.name.data)
        :: !diags
    else if not (Hashtbl.mem visited name) then (
      Hashtbl.replace visited name true;
      Hashtbl.replace in_stack name true;
      List.iter
        (fun (te : Ast.transition_expr Ast.node) ->
          match resolve_name names ~scope (target_name te.data.target) with
          | Some (name, Choice (scope, c)) -> dfs name scope c
          | _ -> ())
        (choice_transitions c);
      Hashtbl.remove in_stack name)
  in
  Hashtbl.iter
    (fun name (node : sm_node) ->
      match node with Choice (scope, c) -> dfs name scope c | State _ -> ())
    names;
  !diags

(* ── Undefined type references ──────────────────────────────────────── *)

let is_builtin_type name =
  match name with
  | "U8" | "U16" | "U32" | "U64" | "I8" | "I16" | "I32" | "I64" | "F32" | "F64"
  | "bool" | "string" ->
      true
  | _ -> false

let verify_type_name ~sm_name ~tu_env env (tn : Ast.type_name Ast.node) =
  match tn.data with
  | Ast.Qual { data = Ast.Unqualified id; loc } ->
      if (not (SMap.mem id.data env.types)) && not (is_builtin_type id.data)
      then [ error ~sm_name loc (Fmt.str "undefined type '%s'" id.data) ]
      else []
  | Ast.Qual ({ data = Ast.Qualified _; _ } as qi) ->
      Check_tu_env.check_symbol_as_type ~scope:sm_name tu_env qi
  | _ -> []

let verify_type_name_opt ~sm_name ~tu_env env = function
  | Some tn -> verify_type_name ~sm_name ~tu_env env tn
  | None -> []

let undef_type_refs ~sm_name ~tu_env env members =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_action a -> verify_type_name_opt ~sm_name ~tu_env env a.type_
      | Ast.Def_guard g -> verify_type_name_opt ~sm_name ~tu_env env g.type_
      | Ast.Def_signal s -> verify_type_name_opt ~sm_name ~tu_env env s.type_
      | Ast.Def_array a -> verify_type_name ~sm_name ~tu_env env a.elt_type
      | Ast.Def_enum e -> verify_type_name_opt ~sm_name ~tu_env env e.type_
      | Ast.Def_struct s ->
          List.concat_map
            (fun ann ->
              let (m : Ast.struct_type_member) =
                (Ast.unannotate ann).Ast.data
              in
              verify_type_name ~sm_name ~tu_env env m.type_)
            s.members
      | _ -> [])
    members

(* ── Undefined constant references ──────────────────────────────────── *)

let rec expr_ident_refs (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Ident id -> [ id ]
  | Ast.Literal _ | Ast.Sizeof _ -> []
  | Ast.Paren inner -> expr_ident_refs inner
  | Ast.Unop (_, inner) -> expr_ident_refs inner
  | Ast.Binop (l, _, r) -> expr_ident_refs l @ expr_ident_refs r
  | Ast.Array es -> List.concat_map expr_ident_refs es
  | Ast.Struct ms ->
      List.concat_map
        (fun (m : Ast.struct_member Ast.node) -> expr_ident_refs m.data.value)
        ms
  | Ast.Dot (e, _) -> expr_ident_refs e
  | Ast.Subscript (e1, e2) -> expr_ident_refs e1 @ expr_ident_refs e2

let verify_expr_constants ~sm_name env (e : Ast.expr Ast.node) =
  let ids = expr_ident_refs e in
  List.concat_map
    (fun (id : Ast.ident Ast.node) ->
      if SMap.mem id.data env.constants || SMap.mem id.data env.types then []
      else [ error ~sm_name id.loc (Fmt.str "undefined constant '%s'" id.data) ])
    ids

let undef_constant_refs ~sm_name env members =
  List.concat_map
    (fun (ann : Ast.state_machine_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_constant c -> verify_expr_constants ~sm_name env c.value
      | Ast.Def_array a -> (
          match a.default with
          | Some e -> verify_expr_constants ~sm_name env e
          | None -> [])
      | Ast.Def_enum e -> (
          List.concat_map
            (fun ann ->
              let (c : Ast.def_enum_constant) = (Ast.unannotate ann).Ast.data in
              match c.value with
              | Some e -> verify_expr_constants ~sm_name env e
              | None -> [])
            e.constants
          @
          match e.default with
          | Some e -> verify_expr_constants ~sm_name env e
          | None -> [])
      | Ast.Def_struct s -> (
          match s.default with
          | Some e -> verify_expr_constants ~sm_name env e
          | None -> [])
      | _ -> [])
    members

(* ── Type safety ────────────────────────────────────────────────────── *)

let is_numeric_type = function Ast.Int _ | Ast.Float _ -> true | _ -> false

let is_string_default (e : Ast.expr Ast.node) =
  match e.data with Ast.Literal (Ast.String _) -> true | _ -> false

(* The fields of a struct default value are fields of the struct. *)
let validate_struct_default ~sm_name (s : Ast.def_struct) =
  match s.default with
  | Some ({ data = Ast.Struct ms; _ } as e) ->
      let defined =
        List.map
          (fun ann ->
            let (m : Ast.struct_type_member) = (Ast.unannotate ann).Ast.data in
            m.name.data)
          s.members
      in
      let provided =
        List.map (fun (m : Ast.struct_member Ast.node) -> m.data.name.data) ms
      in
      let extra =
        List.filter (fun name -> not (List.mem name defined)) provided
      in
      if extra <> [] then
        [
          error ~sm_name e.loc
            (Fmt.str "default value has fields not in struct '%s'" s.name.data);
        ]
      else []
  | _ -> []

let validate_defaults ~sm_name members =
  List.concat_map
    (fun (ann : Ast.state_machine_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_array a -> (
          match a.default with
          | Some e when is_string_default e ->
              if is_numeric_type a.elt_type.data then
                [
                  error ~sm_name e.loc
                    (Fmt.str "cannot convert string to array '%s'" a.name.data);
                ]
              else []
          | _ -> [])
      | Ast.Def_enum e -> (
          match e.default with
          | Some d when is_string_default d ->
              [
                error ~sm_name d.loc
                  (Fmt.str "cannot convert string to enum '%s'" e.name.data);
              ]
          | _ -> [])
      | Ast.Def_struct s -> validate_struct_default ~sm_name s
      | _ -> [])
    members

(** [resolve_type ~tu_env env tn] is [tn] with the type aliases followed,
    stopping at a cycle: those of [env] for a name, those of the translation
    unit [tu_env] for a qualified name. *)
let resolve_type ~tu_env env (tn : Ast.type_name Ast.node) =
  let rec go visited (tn : Ast.type_name Ast.node) =
    match tn.data with
    | Ast.Qual { data = Ast.Unqualified id; _ } -> (
        match SMap.find_opt id.data env.type_aliases with
        | Some target when not (List.mem id.data visited) ->
            go (id.data :: visited) target
        | _ -> tn)
    | Ast.Qual { data = Ast.Qualified _; _ } ->
        { tn with data = Check_tu_env.resolve_alias tu_env tn.data }
    | _ -> tn
  in
  go [] tn

let is_numeric_resolved ~tu_env env tn =
  let resolved = resolve_type ~tu_env env tn in
  match resolved.data with
  | Ast.Int _ | Ast.Float _ -> true
  | Ast.Bool -> true
  | _ -> false

let validate_formats ~sm_name ~tu_env env members =
  List.concat_map
    (fun (ann : Ast.state_machine_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_array a -> (
          match a.format with
          | Some fmt ->
              if not (is_numeric_resolved ~tu_env env a.elt_type) then
                [
                  error ~sm_name fmt.loc
                    (Fmt.str
                       "invalid format: element type of array '%s' is not \
                        numeric"
                       a.name.data);
                ]
              else []
          | None -> [])
      | Ast.Def_struct s ->
          List.concat_map
            (fun ann ->
              let (m : Ast.struct_type_member) =
                (Ast.unannotate ann).Ast.data
              in
              match m.format with
              | Some fmt ->
                  if not (is_numeric_resolved ~tu_env env m.type_) then
                    [
                      error ~sm_name fmt.loc
                        (Fmt.str
                           "invalid format: type of member '%s' is not numeric"
                           m.name.data);
                    ]
                  else []
              | None -> [])
            s.members
      | _ -> [])
    members

(* ── Initial transition scope validation ────────────────────────────── *)

(** Collect names of states and choices directly defined in a state. *)
let state_local_names (st : Ast.def_state) =
  let names = Hashtbl.create 8 in
  List.iter
    (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_state s -> Hashtbl.replace names s.name.data true
      | Ast.Def_choice c -> Hashtbl.replace names c.name.data true
      | _ -> ())
    st.members;
  names

(** Collect names of states and choices directly defined at SM top level. *)
let sm_local_names members =
  let names = Hashtbl.create 16 in
  List.iter
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_state s -> Hashtbl.replace names s.name.data true
      | Ast.Def_choice c -> Hashtbl.replace names c.name.data true
      | _ -> ())
    members;
  names

(** Follow a choice chain and collect all terminal (non-choice) targets. *)
let rec terminal_targets names visited ~scope (qi : Ast.qual_ident Ast.node) =
  match resolve_name names ~scope (target_name qi) with
  | Some (q, Choice _) when Hashtbl.mem visited q -> []
  | Some (q, Choice (scope, c)) ->
      Hashtbl.replace visited q true;
      List.concat_map
        (fun (te : Ast.transition_expr Ast.node) ->
          terminal_targets names visited ~scope te.data.target)
        (choice_transitions c)
  | _ -> [ qi ]

let validate_initial_scope ~sm_name names ~scope local_names
    (te : Ast.transition_expr Ast.node) scope_desc =
  let visited = Hashtbl.create 8 in
  let terminals = terminal_targets names visited ~scope te.data.target in
  List.concat_map
    (fun (qi : Ast.qual_ident Ast.node) ->
      if is_qualified_target qi then
        [
          error ~sm_name te.loc
            (Fmt.str "initial transition of %s may not target substate '%s'"
               scope_desc (target_name qi));
        ]
      else
        let name = target_name qi in
        if not (Hashtbl.mem local_names name) then
          [
            error ~sm_name te.loc
              (Fmt.str
                 "initial transition of %s must target a state or choice \
                  defined in the same scope (target '%s' is not local)"
                 scope_desc name);
          ]
        else [])
    terminals

let validate_sm_initial_scope ~sm_name members =
  let names = sm_names members in
  let local = sm_local_names members in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Initial te ->
          validate_initial_scope ~sm_name names ~scope:"" local te
            "state machine"
      | _ -> [])
    members

(** [state_scope ~scope st] is the scope of the members of [st], defined in
    [scope]. *)
let state_scope ~scope (st : Ast.def_state) =
  if scope = "" then st.name.data else scope ^ "." ^ st.name.data

let rec validate_state_initial_scope ~sm_name names ~scope (st : Ast.def_state)
    =
  let scope = state_scope ~scope st in
  let local = state_local_names st in
  let self_diags =
    List.concat_map
      (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Initial te ->
            validate_initial_scope ~sm_name names ~scope local te
              (Fmt.str "state '%s'" st.name.data)
        | _ -> [])
      st.members
  in
  let nested =
    List.concat_map
      (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_state sub ->
            validate_state_initial_scope ~sm_name names ~scope sub
        | _ -> [])
      st.members
  in
  self_diags @ nested

(* ── Typed element mismatch detection ───────────────────────────────── *)

let string_of_type_name (tn : Ast.type_name) =
  match tn with
  | Ast.Bool -> "bool"
  | Ast.Int Ast.I8 -> "I8"
  | Ast.Int Ast.I16 -> "I16"
  | Ast.Int Ast.I32 -> "I32"
  | Ast.Int Ast.I64 -> "I64"
  | Ast.Int Ast.U8 -> "U8"
  | Ast.Int Ast.U16 -> "U16"
  | Ast.Int Ast.U32 -> "U32"
  | Ast.Int Ast.U64 -> "U64"
  | Ast.Float Ast.F32 -> "F32"
  | Ast.Float Ast.F64 -> "F64"
  | Ast.String _ -> "string"
  | Ast.Qual qi -> Ast.string_of_qual_ident qi.data

let equal_expr (a : Ast.expr Ast.node) (b : Ast.expr Ast.node) =
  match (a.data, b.data) with
  | Ast.Literal a, Ast.Literal b -> a = b
  | _ -> true (* the values are not known here *)

(** Equality up to source locations. *)
let equal_type_name (a : Ast.type_name) (b : Ast.type_name) =
  match (a, b) with
  | Ast.Qual a, Ast.Qual b ->
      Ast.string_of_qual_ident a.data = Ast.string_of_qual_ident b.data
  | Ast.String a, Ast.String b -> Option.equal equal_expr a b
  | _ -> a = b

(** Numeric types that convert to each other by widening, and their width. *)
let numeric (tn : Ast.type_name) =
  match tn with
  | Int I8 -> Some (`Signed, 8)
  | Int I16 -> Some (`Signed, 16)
  | Int I32 -> Some (`Signed, 32)
  | Int I64 -> Some (`Signed, 64)
  | Int U8 -> Some (`Unsigned, 8)
  | Int U16 -> Some (`Unsigned, 16)
  | Int U32 -> Some (`Unsigned, 32)
  | Int U64 -> Some (`Unsigned, 64)
  | Float F32 -> Some (`Float, 32)
  | Float F64 -> Some (`Float, 64)
  | _ -> None

let resolve ~tu_env env (tn : Ast.type_name) =
  (resolve_type ~tu_env env (Ast.node Ast.dummy_loc tn)).data

(** [same_type ~tu_env a b] is [true] if [a] and [b] name one type of the
    translation unit [tu_env], whatever their spelling. *)
let same_type ~tu_env (a : Ast.type_name) (b : Ast.type_name) =
  let full_name (qi : Ast.qual_ident Ast.node) =
    match Check_tu_env.symbol ~want:[ Type ] tu_env qi.data with
    | Some { kind = Type; full_name; _ } -> full_name
    | _ -> Ast.string_of_qual_ident qi.data
  in
  match (a, b) with
  | Ast.Qual a, Ast.Qual b -> String.equal (full_name a) (full_name b)
  | _ -> equal_type_name a b

(** Whether a value of type [a] can be passed where [b] is expected. *)
let converts ~tu_env env a b =
  equal_type_name a b
  ||
  let a = resolve ~tu_env env a and b = resolve ~tu_env env b in
  same_type ~tu_env a b
  ||
  match (numeric a, numeric b) with
  | Some (ka, wa), Some (kb, wb) -> ka = kb && wa <= wb
  | _ -> false

(** The type of the data that reaches a choice. *)
type incoming = Untyped | Typed of Ast.type_name

(** [join_incoming ~tu_env env ~clash previous incoming] is the type of a choice
    that [incoming] reaches, and that [previous] reached before. [clash a b] is
    called when the types [a] and [b] cannot be joined, and the result is then
    [a]. *)
let join_incoming ~tu_env env ~clash previous incoming =
  match (previous, incoming) with
  | None, t -> t
  | Some Untyped, _ | _, Untyped -> Untyped
  | Some (Typed a), Typed b ->
      if converts ~tu_env env b a then Typed a
      else if converts ~tu_env env a b then Typed b
      else (
        clash a b;
        Typed a)

let equal_incoming previous joined =
  match (previous, joined) with
  | Some Untyped, Untyped -> true
  | Some (Typed a), Typed b -> equal_type_name a b
  | _ -> false

(** Type of each choice that is reached, by qualified name, and the pairs of
    types that cannot be joined. One transition without data is enough to make a
    choice untyped. *)
let choice_types ~tu_env env names members =
  let types : (string, incoming) Hashtbl.t = Hashtbl.create 16 in
  let clashes = ref [] in
  let rec reach ~scope incoming (te : Ast.transition_expr Ast.node) =
    match resolve_name names ~scope (target_name te.data.target) with
    | Some (name, Choice (scope, c)) ->
        let previous = Hashtbl.find_opt types name in
        let clash a b =
          if not (List.exists (fun (c', _, _) -> c' == c) !clashes) then
            clashes := (c, a, b) :: !clashes
        in
        let joined = join_incoming ~tu_env env ~clash previous incoming in
        let same = equal_incoming previous joined in
        if not same then (
          Hashtbl.replace types name joined;
          List.iter (reach ~scope joined) (choice_transitions c))
    | _ -> ()
  in
  let rec state ~scope (st : Ast.def_state) =
    let scope = state_scope ~scope st in
    List.iter
      (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Initial te -> reach ~scope Untyped te
        | Ast.Transition { signal = st_signal; action = Transition te; _ } ->
            let incoming =
              match SMap.find_opt st_signal.data env.signal_types with
              | Some (Some t) -> Typed t.data
              | _ -> Untyped
            in
            reach ~scope incoming te
        | Ast.Def_state sub -> state ~scope sub
        | _ -> ())
      st.members
  in
  List.iter
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Initial te -> reach ~scope:"" Untyped te
      | Ast.Def_state st -> state ~scope:"" st
      | _ -> ())
    members;
  (types, List.rev !clashes)

(** Check typed actions in an untyped or typed context. *)
let verify_action_type ~sm_name ~tu_env env ~context_type loc
    (actions : Ast.ident Ast.node list) =
  List.concat_map
    (fun (id : Ast.ident Ast.node) ->
      match SMap.find_opt id.data env.action_types with
      | Some (Some atype) -> (
          match context_type with
          | None ->
              [
                error ~sm_name loc
                  (Fmt.str "typed action '%s' (%s) used in untyped context"
                     id.data
                     (string_of_type_name atype.data));
              ]
          | Some ctx ->
              if converts ~tu_env env ctx atype.data then []
              else
                [
                  error ~sm_name loc
                    (Fmt.str
                       "action '%s' type %s does not match context type %s"
                       id.data
                       (string_of_type_name atype.data)
                       (string_of_type_name ctx));
                ])
      | _ -> [])
    actions

(** Check typed guard in a context. *)
let verify_guard_type ~sm_name ~tu_env env ~context_type loc
    (guard_opt : Ast.ident Ast.node option) =
  match guard_opt with
  | None -> []
  | Some id -> (
      match SMap.find_opt id.data env.guard_types with
      | Some (Some gtype) -> (
          match context_type with
          | None ->
              [
                error ~sm_name loc
                  (Fmt.str "typed guard '%s' (%s) used in untyped context"
                     id.data
                     (string_of_type_name gtype.data));
              ]
          | Some ctx ->
              if converts ~tu_env env ctx gtype.data then []
              else
                [
                  error ~sm_name loc
                    (Fmt.str "guard '%s' type %s does not match context type %s"
                       id.data
                       (string_of_type_name gtype.data)
                       (string_of_type_name ctx));
                ])
      | _ -> [])

(** [choice_type names types ~scope c] is the type of the data that reaches the
    choice [c], defined in [scope], if it is typed. *)
let choice_type names types ~scope (c : Ast.def_choice) =
  match resolve_name names ~scope c.name.data with
  | Some (name, _) -> (
      match Hashtbl.find_opt types name with
      | Some (Typed t) -> Some t
      | Some Untyped | None -> None)
  | None -> None

let check_choice_typed ~sm_name ~tu_env env ~context_type (c : Ast.def_choice) =
  List.concat_map
    (fun cm ->
      match cm with
      | Ast.If (guard_opt, te) ->
          verify_guard_type ~sm_name ~tu_env env ~context_type te.loc guard_opt
          @ verify_action_type ~sm_name ~tu_env env ~context_type te.loc
              te.data.actions
      | Ast.Else te ->
          verify_action_type ~sm_name ~tu_env env ~context_type te.loc
            te.data.actions)
    c.members

(* The guard and actions of a transition take the type of its signal. *)
let check_transition_typed ~sm_name ~tu_env env (tr : Ast.spec_state_transition)
    =
  let sig_type =
    match SMap.find_opt tr.signal.data env.signal_types with
    | Some opt -> Option.map (fun n -> n.Ast.data) opt
    | None -> None
  in
  let guard_diags =
    verify_guard_type ~sm_name ~tu_env env ~context_type:sig_type tr.signal.loc
      tr.guard
  in
  let action_diags =
    match tr.action with
    | Ast.Transition te ->
        verify_action_type ~sm_name ~tu_env env ~context_type:sig_type
          tr.signal.loc te.data.actions
    | Ast.Do actions ->
        verify_action_type ~sm_name ~tu_env env ~context_type:sig_type
          tr.signal.loc actions
  in
  guard_diags @ action_diags

(* Entry and exit actions run without data. *)
let check_entry_exit_typed ~sm_name ~tu_env env (st : Ast.def_state) actions =
  let loc = match actions with a :: _ -> a.Ast.loc | [] -> st.name.loc in
  verify_action_type ~sm_name ~tu_env env ~context_type:None loc actions

let typed_element_checks ~sm_name ~tu_env env members =
  let names = sm_names members in
  let types, clashes = choice_types ~tu_env env names members in
  let choice_diags =
    List.map
      (fun ((c : Ast.def_choice), a, b) ->
        errorf ~sm_name c.name.loc "incompatible types at choice '%s': %s vs %s"
          c.name.data (string_of_type_name a) (string_of_type_name b))
      clashes
  in
  let choice ~scope c =
    let context_type = choice_type names types ~scope c in
    check_choice_typed ~sm_name ~tu_env env ~context_type c
  in
  let initial (te : Ast.transition_expr Ast.node) =
    verify_action_type ~sm_name ~tu_env env ~context_type:None te.loc
      te.data.actions
  in
  let rec from_state ~scope (st : Ast.def_state) =
    let scope = state_scope ~scope st in
    List.concat_map
      (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Initial te -> initial te
        | Ast.Entry actions | Ast.Exit actions ->
            check_entry_exit_typed ~sm_name ~tu_env env st actions
        | Ast.Transition tr -> check_transition_typed ~sm_name ~tu_env env tr
        | Ast.Def_choice c -> choice ~scope c
        | Ast.Def_state sub -> from_state ~scope sub
        | _ -> [])
      st.members
  in
  let from_sm ms =
    List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Initial te -> initial te
        | Ast.Def_choice c -> choice ~scope:"" c
        | Ast.Def_state st -> from_state ~scope:"" st
        | _ -> [])
      ms
  in
  choice_diags @ from_sm members

(* ── Public entry point ─────────────────────────────────────────────── *)

let run ~sm_name ~sm_loc ~tu_env env members =
  let dup_names = duplicate_names ~sm_name members in
  let state_dup_names =
    List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_state st -> state_duplicate_names ~sm_name st
        | _ -> [])
      members
  in
  let initial = validate_sm_initial ~sm_name ~sm_loc members in
  let state_initial =
    List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_state st -> validate_state_initial ~sm_name st
        | _ -> [])
      members
  in
  let undef = sm_undef_refs ~sm_name env members in
  let dup_signals = collect_dup_signals ~sm_name members in
  let reachability = unreachable ~sm_name members in
  let cycles = choice_cycles ~sm_name members in
  let undef_types = undef_type_refs ~sm_name ~tu_env env members in
  let undef_consts = undef_constant_refs ~sm_name env members in
  let defaults = validate_defaults ~sm_name members in
  let formats = validate_formats ~sm_name ~tu_env env members in
  let names = sm_names members in
  let scope =
    validate_sm_initial_scope ~sm_name members
    @ List.concat_map
        (fun ann ->
          match (Ast.unannotate ann).Ast.data with
          | Ast.Def_state st ->
              validate_state_initial_scope ~sm_name names ~scope:"" st
          | _ -> [])
        members
  in
  let typed = typed_element_checks ~sm_name ~tu_env env members in
  dup_names @ state_dup_names @ initial @ state_initial @ undef @ dup_signals
  @ reachability @ cycles @ undef_types @ undef_consts @ defaults @ formats
  @ scope @ typed
