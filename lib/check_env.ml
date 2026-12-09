module SMap = Map.Make (String)
module SSet = Set.Make (String)

type scope =
  ([ `Module | `Component | `State_machine | `Topology ] * string) list

type diagnostic = {
  severity : [ `Error | `Warning ];
  loc : Ast.loc;
  scope : scope;
  msg : string;
}

(* A state machine encloses no other scope. *)
let state_machine_of d =
  match List.rev d.scope with
  | (`State_machine, name) :: _ -> Some name
  | _ -> None

let pp_diagnostic ppf d =
  let sev = match d.severity with `Error -> "error" | `Warning -> "warning" in
  match state_machine_of d with
  | Some sm -> Fmt.pf ppf "%a: %s in SM '%s': %s" Ast.pp_loc d.loc sev sm d.msg
  | None -> Fmt.pf ppf "%a: %s: %s" Ast.pp_loc d.loc sev d.msg

let error ~scope loc msg = { severity = `Error; loc; scope; msg }
let errorf ~scope loc fmt = Fmt.kstr (error ~scope loc) fmt
let warning ~scope loc msg = { severity = `Warning; loc; scope; msg }
let warningf ~scope loc fmt = Fmt.kstr (warning ~scope loc) fmt

type level = Off | Warning | Error

let run_analysis level f =
  match level with
  | Off -> []
  | Warning -> f ()
  | Error ->
      f () |> List.map (fun (d : diagnostic) -> { d with severity = `Error })

type env = {
  actions : Ast.loc SMap.t;
  guards : Ast.loc SMap.t;
  signals : Ast.loc SMap.t;
  states : Ast.loc SMap.t;
  choices : Ast.loc SMap.t;
  action_types : Ast.type_name Ast.node option SMap.t;
  guard_types : Ast.type_name Ast.node option SMap.t;
  signal_types : Ast.type_name Ast.node option SMap.t;
}

let empty_env =
  {
    actions = SMap.empty;
    guards = SMap.empty;
    signals = SMap.empty;
    states = SMap.empty;
    choices = SMap.empty;
    action_types = SMap.empty;
    guard_types = SMap.empty;
    signal_types = SMap.empty;
  }

let env_add_sm_member env = function
  | Ast.Def_action a ->
      {
        env with
        actions = SMap.add a.name.data a.name.loc env.actions;
        action_types = SMap.add a.name.data a.type_ env.action_types;
      }
  | Ast.Def_guard g ->
      {
        env with
        guards = SMap.add g.name.data g.name.loc env.guards;
        guard_types = SMap.add g.name.data g.type_ env.guard_types;
      }
  | Ast.Def_signal s ->
      {
        env with
        signals = SMap.add s.name.data s.name.loc env.signals;
        signal_types = SMap.add s.name.data s.type_ env.signal_types;
      }
  | Ast.Def_state s ->
      { env with states = SMap.add s.name.data s.name.loc env.states }
  | Ast.Def_choice c ->
      { env with choices = SMap.add c.name.data c.name.loc env.choices }
  | _ -> env

let build_sm_env members =
  List.fold_left
    (fun env ann -> env_add_sm_member env (Ast.unannotate ann).Ast.data)
    empty_env members

let build_state_env (st : Ast.def_state) parent_env =
  List.fold_left
    (fun env (ann : Ast.state_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_state s ->
          { env with states = SMap.add s.name.data s.name.loc env.states }
      | Ast.Def_choice c ->
          { env with choices = SMap.add c.name.data c.name.loc env.choices }
      | _ -> env)
    parent_env st.members

let special_port_type = function
  | Ast.Command_recv -> "Fw.Cmd"
  | Command_reg -> "Fw.CmdReg"
  | Command_resp -> "Fw.CmdResponse"
  | Event -> "Fw.Log"
  | Param_get -> "Fw.PrmGet"
  | Param_set -> "Fw.PrmSet"
  | Product_get -> "Fw.DpGet"
  | Product_recv -> "Fw.DpResponse"
  | Product_request -> "Fw.DpRequest"
  | Product_send -> "Fw.DpSend"
  | Telemetry -> "Fw.Tlm"
  | Text_event -> "Fw.LogText"
  | Time_get -> "Fw.Time"

let general_of_special (s : Ast.port_instance_special) :
    Ast.port_instance_general =
  let loc = s.name.loc in
  let port =
    match String.split_on_char '.' (special_port_type s.kind) with
    | [ m; p ] ->
        Ast.Qualified
          (Ast.node loc (Ast.Unqualified (Ast.node loc m)), Ast.node loc p)
    | _ -> assert false
  in
  let gen_kind : Ast.general_port_kind =
    match (s.kind, s.input_kind) with
    | Command_recv, _ | Product_recv, (None | Some Sync) -> Sync_input
    | Product_recv, Some Async -> Async_input
    | Product_recv, Some Guarded -> Guarded_input
    | _ -> Output
  in
  {
    kind = gen_kind;
    name = s.name;
    size = None;
    port = Some (Ast.node loc port);
    priority = s.priority;
    queue_full = s.queue_full;
  }

let target_name (qi : Ast.qual_ident Ast.node) =
  Ast.string_of_qual_ident qi.data

let is_qualified_target (qi : Ast.qual_ident Ast.node) =
  match qi.data with
  | Ast.Qualified _ -> true
  | Ast.Unqualified _ | Ast.Absolute _ -> false

type sm_node =
  | State of Ast.def_state Ast.node
  | Choice of string * Ast.def_choice Ast.node

type sm_names = (string, sm_node) Hashtbl.t

let qualify_name scope name = if scope = "" then name else scope ^ "." ^ name

let sm_names members =
  let names = Hashtbl.create 16 in
  let choice scope (c : Ast.def_choice Ast.node) =
    let name = qualify_name scope c.data.name.data in
    Hashtbl.replace names name (Choice (scope, c))
  in
  let rec state scope (st : Ast.def_state Ast.node) =
    let name = qualify_name scope st.data.name.data in
    Hashtbl.replace names name (State st);
    List.iter
      (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
        let n = Ast.unannotate ann in
        match n.Ast.data with
        | Ast.Def_state sub -> state name { n with data = sub }
        | Ast.Def_choice c -> choice name { n with data = c }
        | _ -> ())
      st.data.members
  in
  List.iter
    (fun ann ->
      let n = Ast.unannotate ann in
      match n.Ast.data with
      | Ast.Def_state st -> state "" { n with data = st }
      | Ast.Def_choice c -> choice "" { n with data = c }
      | _ -> ())
    members;
  names

let rec resolve_name names ~scope name =
  let q = qualify_name scope name in
  match Hashtbl.find_opt names q with
  | Some node -> Some (q, node)
  | None when scope = "" -> None
  | None ->
      let scope =
        match String.rindex_opt scope '.' with
        | Some i -> String.sub scope 0 i
        | None -> ""
      in
      resolve_name names ~scope name

let target_node names ~scope (qi : Ast.qual_ident Ast.node) =
  let scope = if Ast.is_absolute qi.data then "" else scope in
  resolve_name names ~scope (target_name qi)

let choice_transitions (c : Ast.def_choice) = [ c.if_; c.else_ ]

let state_direct_signals (st : Ast.def_state) =
  List.fold_left
    (fun acc ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Transition tr -> SSet.add tr.signal.data acc
      | _ -> acc)
    SSet.empty st.members

let state_has_substates (st : Ast.def_state) =
  List.exists
    (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_state _ -> true
      | _ -> false)
    st.members

let collect_substates (st : Ast.def_state) =
  List.filter_map
    (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_state sub -> Some sub
      | _ -> None)
    st.members

let collect_sm_states members =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_state st -> Some st
      | _ -> None)
    members
