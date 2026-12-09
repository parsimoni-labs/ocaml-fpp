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

(* Each element of [xs], [Ok] if it repeats no key of one before it, and
   [Error] with the key it repeats and the first element with that key. *)
let firsts_and_repeats keys xs =
  let firsts = Hashtbl.create 16 in
  List.map
    (fun x ->
      let ks = keys x in
      let first k =
        Option.map (fun y -> (x, k, y)) (Hashtbl.find_opt firsts k)
      in
      match List.find_map first ks with
      | Some repeat -> Error repeat
      | None ->
          List.iter (fun k -> Hashtbl.replace firsts k x) ks;
          Ok x)
    xs

let repeats keys xs =
  List.filter_map
    (function Ok _ -> None | Error r -> Some r)
    (firsts_and_repeats keys xs)

let distinct keys xs =
  List.filter_map Result.to_option (firsts_and_repeats keys xs)

let duplicate ~scope ~previous loc msg first =
  errorf ~scope loc "%s (previous %s at %a)" msg previous Ast.pp_loc first

let duplicates ~scope ~previous xs =
  List.map
    (fun ((_, loc, msg), _, (_, first, _)) ->
      duplicate ~scope ~previous loc msg first)
    (repeats (fun (k, _, _) -> [ k ]) xs)

let redefinition ~scope loc name first =
  duplicate ~scope ~previous:"definition" loc
    (Fmt.str "redefinition of symbol '%s'" name)
    first

type 'a cycles = {
  closed : 'a list list;
  returns : 'a list;
  components : 'a list list;
}

(* The nodes of [path], the path of the search innermost first, from its end
   back to [w], which closes a cycle. *)
let cycle_to w path =
  let rec take = function
    | [] -> []
    | v :: rest -> if v = w then [ v ] else v :: take rest
  in
  List.rev (take path)

(* Tarjan's search of strongly connected components, which also finds the
   edges back to a node on the path of the search. *)
let cycles ~succs roots =
  let index = Hashtbl.create 16 and low = Hashtbl.create 16 in
  let on_stack = Hashtbl.create 16 and on_path = Hashtbl.create 16 in
  let stack = ref [] and path = ref [] in
  let closed = ref [] and components = ref [] in
  let lower v n = if n < Hashtbl.find low v then Hashtbl.replace low v n in
  let rec pop v =
    match !stack with
    | [] -> []
    | w :: rest ->
        stack := rest;
        Hashtbl.remove on_stack w;
        if w = v then [ w ] else w :: pop v
  in
  let rec visit v =
    let i = Hashtbl.length index in
    Hashtbl.replace index v i;
    Hashtbl.replace low v i;
    stack := v :: !stack;
    Hashtbl.replace on_stack v ();
    path := v :: !path;
    Hashtbl.replace on_path v ();
    List.iter
      (fun w ->
        if not (Hashtbl.mem index w) then (
          visit w;
          lower v (Hashtbl.find low w))
        else if Hashtbl.mem on_stack w then (
          lower v (Hashtbl.find index w);
          if Hashtbl.mem on_path w then closed := cycle_to w !path :: !closed))
      (succs v);
    path := List.tl !path;
    Hashtbl.remove on_path v;
    if Hashtbl.find low v = i then components := pop v :: !components
  in
  List.iter (fun v -> if not (Hashtbl.mem index v) then visit v) roots;
  let closed = List.rev !closed in
  let returns = List.map List.hd (distinct (fun c -> [ List.hd c ]) closed) in
  { closed; returns; components = !components }

type level = Off | Warning | Error

let run_analysis level f =
  match level with
  | Off -> []
  | Warning -> f ()
  | Error ->
      f () |> List.map (fun (d : diagnostic) -> { d with severity = `Error })

let string_length_type = [ "FwSizeStoreType" ]
let string_size_default = [ "FW_FIXED_LENGTH_STRING_SIZE" ]

let special_port_type = function
  | Ast.Command_recv -> [ "Fw"; "Cmd" ]
  | Command_reg -> [ "Fw"; "CmdReg" ]
  | Command_resp -> [ "Fw"; "CmdResponse" ]
  | Event -> [ "Fw"; "Log" ]
  | Param_get -> [ "Fw"; "PrmGet" ]
  | Param_set -> [ "Fw"; "PrmSet" ]
  | Product_get -> [ "Fw"; "DpGet" ]
  | Product_recv -> [ "Fw"; "DpResponse" ]
  | Product_request -> [ "Fw"; "DpRequest" ]
  | Product_send -> [ "Fw"; "DpSend" ]
  | Telemetry -> [ "Fw"; "Tlm" ]
  | Text_event -> [ "Fw"; "LogText" ]
  | Time_get -> [ "Fw"; "Time" ]

let general_of_special (s : Ast.port_instance_special) :
    Ast.port_instance_general =
  let loc = s.name.loc in
  let port = Ast.qual_ident_of_path loc (special_port_type s.kind) in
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
  | Choice of Ast.def_choice Ast.node

type sm_names = {
  table : (string, sm_node) Hashtbl.t;
  nodes : (string * sm_node) list;
  root : Ast.state_member Ast.node list;
  members : (string * Ast.state_member Ast.node) list;
}

let qualify_name scope name = if scope = "" then name else scope ^ "." ^ name
let scope_of q = String.concat "." (fst (Ast.split_name q))

(* The members of a state machine that a state can have too. *)
let state_member : Ast.state_machine_member -> Ast.state_member option =
  function
  | Def_state s -> Some (Def_state s)
  | Def_choice c -> Some (Def_choice c)
  | Initial te -> Some (Initial te)
  | _ -> None

let sm_names sm_members =
  let table = Hashtbl.create 16 in
  let nodes = ref [] in
  let members = ref [] in
  let add q node =
    Hashtbl.replace table q node;
    nodes := (q, node) :: !nodes
  in
  let rec member scope (n : Ast.state_member Ast.node) =
    members := (scope, n) :: !members;
    match n.data with
    | Def_state st ->
        let q = qualify_name scope st.name.data in
        add q (State { n with data = st });
        List.iter (fun ann -> member q (Ast.unannotate ann)) st.members
    | Def_choice c ->
        add (qualify_name scope c.name.data) (Choice { n with data = c })
    | _ -> ()
  in
  let root =
    List.filter_map
      (fun ann ->
        let n = Ast.unannotate ann in
        Option.map (fun m -> { n with Ast.data = m }) (state_member n.data))
      sm_members
  in
  List.iter (member "") root;
  { table; nodes = List.rev !nodes; root; members = List.rev !members }

let nodes names = names.nodes
let find names q = Hashtbl.find_opt names.table q
let root names = names.root
let members names = names.members

let rec resolve_name names ~scope name =
  let q = qualify_name scope name in
  match find names q with
  | Some node -> Some (q, node)
  | None when scope = "" -> None
  | None -> resolve_name names ~scope:(scope_of scope) name

let resolve_target names ~scope (qi : Ast.qual_ident Ast.node) =
  let absolute = Ast.is_absolute qi.data in
  let scope = if absolute then "" else scope in
  let rec inside (q, node) = function
    | [] -> Ok (q, node)
    | (id : Ast.ident Ast.node) :: rest -> (
        let q = qualify_name q id.data in
        match find names q with
        | Some node -> inside (q, node) rest
        | None -> Error id)
  in
  match Ast.list_of_qual_ident qi.data with
  | [] -> invalid_arg "resolve_target: empty name"
  | (head : Ast.ident Ast.node) :: rest -> (
      match resolve_name names ~scope head.data with
      | Some found -> inside found rest
      | None -> Error (if absolute then { head with loc = qi.loc } else head))

let target_node names ~scope qi =
  Result.to_option (resolve_target names ~scope qi)

let choice_transitions (c : Ast.def_choice) = [ c.if_; c.else_ ]

type use =
  | Action of Ast.ident Ast.node
  | Guard of Ast.ident Ast.node
  | Signal of Ast.ident Ast.node
  | Target of Ast.qual_ident Ast.node

let uses names =
  let trans_expr (te : Ast.transition_expr Ast.node) =
    List.map (fun a -> Action a) te.data.actions @ [ Target te.data.target ]
  in
  let actions = List.map (fun a -> Action a) in
  List.concat_map
    (fun (scope, (n : Ast.state_member Ast.node)) ->
      List.map
        (fun u -> (scope, u))
        (match n.data with
        | Ast.Initial te -> trans_expr te
        | Ast.Transition tr -> (
            Signal tr.signal
            :: Option.to_list (Option.map (fun g -> Guard g) tr.guard)
            @
            match tr.action with
            | Ast.Transition te -> trans_expr te
            | Ast.Do a -> actions a)
        | Ast.Entry a | Ast.Exit a -> actions a
        | Ast.Def_choice c ->
            Guard c.guard :: List.concat_map trans_expr (choice_transitions c)
        | Ast.Def_state _ | Ast.Include _ -> []))
    (members names)

let state_has_substates (st : Ast.def_state) =
  List.exists
    (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_state _ -> true
      | _ -> false)
    st.members

let entry_actions (st : Ast.def_state) =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Entry acts -> acts
      | _ -> [])
    st.members

let exit_actions (st : Ast.def_state) =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with Ast.Exit acts -> acts | _ -> [])
    st.members

let initial_transition members =
  List.find_map
    (fun (n : Ast.state_member Ast.node) ->
      match n.data with Ast.Initial te -> Some te | _ -> None)
    members

(* The initial transitions are followed into the members of each state only,
   so that the descent ends. *)
let rec enter names ((q, node) as n) =
  match node with
  | Choice _ -> Some ([], n)
  | State st when not (state_has_substates st.data) -> Some ([], n)
  | State st -> (
      match initial_transition (List.map Ast.unannotate st.data.members) with
      | None -> None
      | Some te -> (
          match target_node names ~scope:q te.data.target with
          | Some ((q', _) as n') when scope_of q' = q ->
              Option.map
                (fun (steps, n) -> (((q, st), te) :: steps, n))
                (enter names n')
          | _ -> None))

let reach ?enter:(entering = false) names ~scope qi =
  let visited = Hashtbl.create 8 in
  let rec go ~scope (qi : Ast.qual_ident Ast.node) =
    let n = target_node names ~scope qi in
    let n =
      if entering then Option.bind n (fun n -> Option.map snd (enter names n))
      else n
    in
    match n with
    | Some (q, Choice _) when Hashtbl.mem visited q -> []
    | Some (q, Choice c) ->
        Hashtbl.replace visited q ();
        List.concat_map
          (fun (te : Ast.transition_expr Ast.node) ->
            go ~scope:(scope_of q) te.data.target)
          (choice_transitions c.data)
    | n -> [ (qi, n) ]
  in
  go ~scope qi

let rec ancestors names q =
  let p = scope_of q in
  match find names p with
  | Some (State st) -> (p, st) :: ancestors names p
  | _ -> []

let crossed names ~source ~target =
  let chain q = List.rev (ancestors names q) in
  let from =
    match find names source with
    | Some (State st) -> chain source @ [ (source, st) ]
    | Some (Choice _) | None -> chain source
  in
  let rec drop_common = function
    | (a, _) :: xs, (b, _) :: ys when a = b -> drop_common (xs, ys)
    | exits, entries -> (List.rev exits, entries)
  in
  drop_common (from, chain target)

let transitions names q =
  let own (st : Ast.def_state Ast.node) =
    List.filter_map
      (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Transition tr -> Some tr
        | _ -> None)
      st.data.members
  in
  let rec from handled = function
    | [] -> []
    | (q, st) :: up ->
        let trs =
          List.filter
            (fun (tr : Ast.spec_state_transition) ->
              not (SSet.mem tr.signal.data handled))
            (own st)
        in
        let signal handled (tr : Ast.spec_state_transition) =
          SSet.add tr.signal.data handled
        in
        List.map (fun tr -> (q, tr)) trs
        @ from (List.fold_left signal handled trs) up
  in
  match find names q with
  | Some (State st) -> from SSet.empty ((q, st) :: ancestors names q)
  | Some (Choice _) | None -> []

let leaves names =
  List.filter_map
    (function
      | q, State st when not (state_has_substates st.data) -> Some (q, st)
      | _ -> None)
    names.nodes

type env = {
  names : sm_names;
  actions : Ast.loc SMap.t;
  guards : Ast.loc SMap.t;
  signals : Ast.loc SMap.t;
  action_types : Ast.type_name Ast.node option SMap.t;
  guard_types : Ast.type_name Ast.node option SMap.t;
  signal_types : Ast.type_name Ast.node option SMap.t;
}

let empty_env names =
  {
    names;
    actions = SMap.empty;
    guards = SMap.empty;
    signals = SMap.empty;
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
  | _ -> env

let build_sm_env members =
  List.fold_left
    (fun env ann -> env_add_sm_member env (Ast.unannotate ann).Ast.data)
    (empty_env (sm_names members))
    members
