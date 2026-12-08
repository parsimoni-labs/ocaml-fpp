(** Component member validation.

    Validates all aspects of component definitions: port requirements, member
    IDs, duplicate detection, type references, and special port constraints.
    Also validates port definitions and interface definitions. This module is
    internal to the [fpp] library. *)

open Check_env
open Check_tu_env

(* ── Component member predicates ──────────────────────────────────── *)

let has_async_input (comp : Ast.def_component) =
  List.exists
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_instance (General g) -> g.kind = Async_input
      | Ast.Spec_port_instance (Special s) -> (
          match s.input_kind with Some Async -> true | _ -> false)
      | Ast.Spec_internal_port _ -> true
      | Ast.Spec_command c -> c.kind = Async
      | Ast.Spec_sm_instance _ -> true
      | _ -> false)
    comp.members

let has_special_port kind (comp : Ast.def_component) =
  List.exists
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_instance (Special s) -> s.kind = kind
      | _ -> false)
    comp.members

let has_commands (comp : Ast.def_component) =
  List.exists
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_command _ -> true
      | _ -> false)
    comp.members

let has_events (comp : Ast.def_component) =
  List.exists
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_event _ -> true
      | _ -> false)
    comp.members

let has_params (comp : Ast.def_component) =
  List.exists
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_param _ -> true
      | _ -> false)
    comp.members

let has_telemetry (comp : Ast.def_component) =
  List.exists
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_tlm_channel _ -> true
      | _ -> false)
    comp.members

let has_containers (comp : Ast.def_component) =
  List.exists
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_container _ -> true
      | _ -> false)
    comp.members

let has_records (comp : Ast.def_component) =
  List.exists
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_record _ -> true
      | _ -> false)
    comp.members

(* ── Component-local type environment ─────────────────────────────── *)

let build_comp_types (comp : Ast.def_component) =
  let types = Hashtbl.create 8 in
  let constants = Hashtbl.create 8 in
  List.iter
    (fun (ann : Ast.component_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_abs_type t -> Hashtbl.replace types t.name.data true
      | Ast.Def_alias_type t -> Hashtbl.replace types t.name.data true
      | Ast.Def_array a -> Hashtbl.replace types a.name.data true
      | Ast.Def_enum e ->
          Hashtbl.replace types e.name.data true;
          List.iter
            (fun ann ->
              let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
              Hashtbl.replace constants c.name.data true)
            e.constants
      | Ast.Def_struct s -> Hashtbl.replace types s.name.data true
      | Ast.Def_constant c -> Hashtbl.replace constants c.name.data true
      | _ -> ())
    comp.members;
  (types, constants)

(* ── Port type checks ─────────────────────────────────────────────── *)

let check_async_port_type ~scope tu_env (qi : Ast.qual_ident Ast.node) port_name
    =
  let port_def =
    Option.map snd (find tu_env (fun env -> env.port_defs) qi.data)
  in
  match port_def with
  | Some p -> (
      match p.return with
      | Some _ ->
          [
            error ~sm_name:scope qi.loc
              (Fmt.str "async input port '%s' cannot have return type" port_name);
          ]
      | None -> [])
  | None -> []

let check_internal_port_params ~scope (ip : Ast.spec_internal_port) =
  let diags = ref [] in
  List.iter
    (fun ann ->
      let fp : Ast.formal_param = (Ast.unannotate ann).Ast.data in
      if fp.kind = Ref then
        diags :=
          error ~sm_name:scope fp.name.loc
            (Fmt.str "internal port '%s' cannot have ref parameters"
               ip.name.data)
          :: !diags)
    ip.params;
  let seen = Hashtbl.create 4 in
  List.iter
    (fun ann ->
      let fp : Ast.formal_param = (Ast.unannotate ann).Ast.data in
      let name = fp.name.data in
      match Hashtbl.find_opt seen name with
      | Some (prev_loc : Ast.loc) ->
          diags :=
            error ~sm_name:scope fp.name.loc
              (Fmt.str "duplicate parameter '%s' (first at %s:%d:%d)" name
                 prev_loc.Ast.file prev_loc.line prev_loc.col)
            :: !diags
      | None -> Hashtbl.replace seen name fp.name.loc)
    ip.params;
  List.rev !diags

(* Commands and events have no ref parameter. *)
let check_no_ref_params ~scope what (name : Ast.ident Ast.node)
    (params : Ast.formal_param_list) =
  List.filter_map
    (fun ann ->
      let fp : Ast.formal_param = (Ast.unannotate ann).Ast.data in
      if fp.kind = Ref then
        Some
          (errorf ~sm_name:scope fp.name.loc
             "%s '%s' cannot have ref parameters" what name.data)
      else None)
    params

let check_command_params ~scope (cmd : Ast.spec_command) =
  let diags = ref [] in
  let seen = Hashtbl.create 4 in
  List.iter
    (fun ann ->
      let fp : Ast.formal_param = (Ast.unannotate ann).Ast.data in
      let name = fp.name.data in
      match Hashtbl.find_opt seen name with
      | Some (prev_loc : Ast.loc) ->
          diags :=
            error ~sm_name:scope fp.name.loc
              (Fmt.str "duplicate parameter '%s' (first at %s:%d:%d)" name
                 prev_loc.Ast.file prev_loc.line prev_loc.col)
            :: !diags
      | None -> Hashtbl.replace seen name fp.name.loc)
    cmd.params;
  List.rev !diags

(* ── Interface deep async check ───────────────────────────────────── *)

let rec interface_has_async_input_deep tu_env visited (intf : Ast.def_interface)
    =
  List.exists
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Port_instance (General g) -> g.kind = Async_input
      | Ast.Port_instance (Special s) -> (
          match s.input_kind with Some Async -> true | _ -> false)
      | Ast.Import qi -> (
          let name = Ast.string_of_qual_ident qi.data in
          if SSet.mem name visited then false
          else
            let visited' = SSet.add name visited in
            match interface tu_env qi.data with
            | Some sub -> interface_has_async_input_deep tu_env visited' sub
            | None -> false))
    intf.members

(* ── Port requirement checks ──────────────────────────────────────── *)

let string_of_special_port_kind = function
  | Ast.Command_recv -> "command recv"
  | Command_reg -> "command reg"
  | Command_resp -> "command resp"
  | Event -> "event"
  | Param_get -> "param get"
  | Param_set -> "param set"
  | Product_get -> "product get"
  | Product_recv -> "product recv"
  | Product_request -> "product request"
  | Product_send -> "product send"
  | Telemetry -> "telemetry"
  | Text_event -> "text event"
  | Time_get -> "time get"

(* The special ports that a kind of dictionary specifier needs, as the FPP spec
   tables them. *)
let required_ports =
  [
    (has_commands, "commands", [ Ast.Command_recv; Command_reg; Command_resp ]);
    (has_events, "events", [ Event; Text_event; Time_get ]);
    ( has_params,
      "parameters",
      [ Command_recv; Command_reg; Command_resp; Param_get; Param_set ] );
    (has_telemetry, "telemetry", [ Telemetry; Time_get ]);
    ( (fun comp -> has_containers comp || has_records comp),
      "data products",
      [ Product_send; Time_get ] );
  ]

let check_required_ports ~scope (comp : Ast.def_component) =
  List.concat_map
    (fun (has, what, kinds) ->
      if not (has comp) then []
      else
        List.filter_map
          (fun kind ->
            if has_special_port kind comp then None
            else
              Some
                (error ~sm_name:scope comp.name.loc
                   (Fmt.str "component '%s' has %s but no %s port"
                      comp.name.data what
                      (string_of_special_port_kind kind))))
          kinds)
    required_ports

(* [comp_errors ~scope comp fmt] is the error [fmt] about [comp]. *)
let comp_errors ~scope (comp : Ast.def_component) fmt =
  Fmt.kstr (fun msg -> [ error ~sm_name:scope comp.name.loc msg ]) fmt

(* As fpp-check: a component with containers or records gets the buffers of its
   products, synchronously (get) or not (request, answered on recv). *)
let check_product_ports ~scope (comp : Ast.def_component) =
  let err fmt = comp_errors ~scope comp fmt in
  let name = comp.name.data in
  let has kind = has_special_port kind comp in
  let dp = has_containers comp || has_records comp in
  (if dp && not (has Product_get || has Product_request) then
     err "component '%s' has data products but no product get or request port"
       name
   else [])
  @
  if has Product_request && not (has Product_recv) then
    err "component '%s' has a product request port but no product recv port"
      name
  else []

(* A component with containers has records, and the converse. The error is at
   the first specifier of the kind present. *)
let check_containers_and_records ~scope (comp : Ast.def_component) =
  let name = comp.name.data in
  let first p =
    List.find_map
      (fun ann ->
        let n = Ast.unannotate ann in
        if p n.Ast.data then Some n.loc else None)
      comp.members
  in
  let container = first (function Ast.Spec_container _ -> true | _ -> false)
  and record = first (function Ast.Spec_record _ -> true | _ -> false) in
  match (container, record) with
  | Some loc, None ->
      [
        errorf ~sm_name:scope loc "component '%s' has containers but no records"
          name;
      ]
  | None, Some loc ->
      [
        errorf ~sm_name:scope loc "component '%s' has records but no containers"
          name;
      ]
  | _ -> []

let check_product_port_reqs ~scope comp =
  check_product_ports ~scope comp @ check_containers_and_records ~scope comp

let check_port_requirements ~scope (comp : Ast.def_component) =
  let async_diags =
    match comp.kind with
    | Active | Queued ->
        if not (has_async_input comp) then
          [
            error ~sm_name:scope comp.name.loc
              (Fmt.str "%s component '%s' must have at least one async input"
                 (match comp.kind with
                 | Active -> "active"
                 | Queued -> "queued"
                 | Passive -> "passive")
                 comp.name.data);
          ]
        else []
    | Passive -> []
  in
  async_diags
  @ check_required_ports ~scope comp
  @ check_product_port_reqs ~scope comp

(* ── Per-member spec checks ───────────────────────────────────────── *)

let check_command_spec ~scope tu_env (comp : Ast.def_component)
    (cmd : Ast.spec_command) =
  let diags = ref [] in
  let add_all ds = diags := List.rev_append ds !diags in
  if cmd.kind = Async && comp.kind = Passive then
    add_all
      [
        error ~sm_name:scope cmd.name.loc
          (Fmt.str "async command '%s' not allowed in passive component"
             cmd.name.data);
      ];
  (match cmd.opcode with
  | Some e -> add_all (check_nonneg_id ~scope tu_env e "command opcode")
  | None -> ());
  (match cmd.priority with
  | Some e -> add_all (check_numeric_expr ~scope tu_env e "command priority")
  | None -> ());
  (if cmd.kind <> Async then
     match cmd.priority with
     | Some e ->
         add_all
           [
             error ~sm_name:scope e.loc
               "priority not allowed on sync/guarded command";
           ]
     | None -> ());
  (if cmd.kind <> Async then
     match cmd.queue_full with
     | Some qf ->
         add_all
           [
             error ~sm_name:scope qf.loc
               "queue full not allowed on sync/guarded command";
           ]
     | None -> ());
  add_all (check_no_ref_params ~scope "command" cmd.name cmd.params);
  add_all (check_command_params ~scope cmd);
  List.rev !diags

let max_throttle = 0x7FFF_FFFF

(* A throttle period converts to [{ seconds: U32, useconds: U32 }], and its
   microseconds are fewer than a million. *)
let check_throttle_period ~scope tu_env (e : Ast.expr Ast.node) =
  let period = "{ seconds: U32, useconds: U32 }" in
  let range name max = function
    | (Int n | Enum { value = n; _ }) when n < 0 || n > max ->
        [
          errorf ~sm_name:scope e.loc "%s %d is out of range [0, %d]" name n max;
        ]
    | Int _ | Float _ | Enum _ | Unknown -> []
    | Bool _ | String _ | Array _ | Struct _ ->
        [ errorf ~sm_name:scope e.loc "cannot convert %s to U32" name ]
  in
  let members = [ ("seconds", 0xFFFF_FFFF); ("useconds", 999_999) ] in
  let v, diags = eval_expr ~scope tu_env e in
  diags
  @
  match v with
  | Struct ms -> (
      match List.find_opt (fun (m, _) -> not (List.mem_assoc m members)) ms with
      | Some (m, _) ->
          [
            errorf ~sm_name:scope e.loc
              "cannot convert a struct with member %s to %s" m period;
          ]
      | None ->
          List.concat_map (fun (m, v) -> range m (List.assoc m members) v) ms)
  | (Int _ | Float _ | Enum _) as v ->
      List.concat_map (fun (m, max) -> range m max v) members
  | Unknown -> []
  | Bool _ | String _ | Array _ ->
      [ errorf ~sm_name:scope e.loc "cannot convert to %s" period ]

let check_event_spec ~scope ~loc tu_env (ev : Ast.spec_event) =
  let diags = ref [] in
  let add_all ds = diags := List.rev_append ds !diags in
  (match ev.id with
  | Some e -> add_all (check_nonneg_id ~scope tu_env e "event ID")
  | None -> ());
  add_all (check_no_ref_params ~scope "event" ev.name ev.params);
  add_all
    (check_format ~scope tu_env ev.format
       (List.map
          (fun ann ->
            let fp : Ast.formal_param = (Ast.unannotate ann).Ast.data in
            fp.type_)
          ev.params));
  (match ev.throttle with
  | Some t -> (
      add_all (check_numeric_expr ~scope tu_env t.count "throttle count");
      (match t.every with
      | Some e -> add_all (check_throttle_period ~scope tu_env e)
      | None -> ());
      let v, _ = eval_expr ~scope tu_env t.count in
      match v with
      | Int n when n < 0 ->
          add_all
            [
              error ~sm_name:scope t.count.loc
                "throttle count must be non-negative";
            ]
      | Int 0 ->
          add_all [ error ~sm_name:scope loc "throttle count must be positive" ]
      | Int n when n > max_throttle ->
          add_all
            [
              errorf ~sm_name:scope t.count.loc
                "throttle count %d is out of range [1, %d]" n max_throttle;
            ]
      | _ -> ())
  | None -> ());
  List.rev !diags

(* Priority and queue full are for async input ports only. *)
let check_non_async_general ~scope (g : Ast.port_instance_general) =
  (match g.priority with
    | Some e ->
        [ error ~sm_name:scope e.loc "priority not allowed on non-async port" ]
    | None -> [])
  @
  match g.queue_full with
  | Some qf ->
      [ error ~sm_name:scope qf.loc "queue full not allowed on non-async port" ]
  | None -> []

let check_general_port_type ~scope tu_env (g : Ast.port_instance_general) =
  match g.port with
  | Some qi ->
      check_symbol_as_port ~scope tu_env qi
      @
      if g.kind = Async_input then
        check_async_port_type ~scope tu_env qi g.name.data
      else []
  | None -> []

let check_general_port_spec ~scope tu_env (comp : Ast.def_component)
    (g : Ast.port_instance_general) =
  (if g.kind = Async_input && comp.kind = Passive then
     [
       error ~sm_name:scope g.name.loc
         (Fmt.str "async input port '%s' not allowed in passive component"
            g.name.data);
     ]
   else [])
  @ (match g.priority with
    | Some e -> check_numeric_expr ~scope tu_env e "port priority"
    | None -> [])
  @ (if g.kind <> Async_input then check_non_async_general ~scope g else [])
  @ (match g.size with
    | Some e -> check_numeric_expr ~scope tu_env e "port array size"
    | None -> [])
  @ check_general_port_type ~scope tu_env g

(* ── Component type definition checks ─────────────────────────────── *)

let check_undef_refs ~scope tu_env comp_types comp_constants
    (e : Ast.expr Ast.node) =
  let ids = Check_core.expr_ident_refs e in
  List.concat_map
    (fun (id : Ast.ident Ast.node) ->
      if
        (not (Hashtbl.mem comp_constants id.data))
        && (not (Hashtbl.mem comp_types id.data))
        && Option.is_none (SMap.find_opt id.data tu_env.constants)
        && Option.is_none (resolve_symbol tu_env (Ast.Unqualified id))
      then
        [
          error ~sm_name:scope id.loc (Fmt.str "undefined symbol '%s'" id.data);
        ]
      else [])
    ids

(* The undefined names of the default of a definition of a component. Its
   other checks are those of the definitions of any scope, in {!Check_def}. *)
let check_default_refs ~scope tu_env comp_types comp_constants = function
  | Some e -> check_undef_refs ~scope tu_env comp_types comp_constants e
  | None -> []

let check_enum_def ~scope tu_env comp_types comp_constants (e : Ast.def_enum) =
  let diags = ref [] in
  let add_all ds = diags := List.rev_append ds !diags in
  List.iter
    (fun ann ->
      let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
      match c.value with
      | Some expr ->
          let ids = Check_core.expr_ident_refs expr in
          List.iter
            (fun (id : Ast.ident Ast.node) ->
              if
                (not (Hashtbl.mem comp_constants id.data))
                && (not (Hashtbl.mem comp_types id.data))
                && not
                     (SMap.mem id.data
                        (match resolve_symbol tu_env (Ast.Unqualified id) with
                        | Some (Constant, _) -> SMap.singleton id.data ()
                        | _ -> SMap.empty))
              then
                add_all
                  [
                    error ~sm_name:scope id.loc
                      (Fmt.str "undefined constant '%s'" id.data);
                  ])
            ids
      | None -> ())
    e.constants;
  List.rev !diags

(* ── Special port and constant helpers ────────────────────────────── *)

let special_port_allows_input_kind = function
  | Ast.Product_recv -> true
  | Command_recv | Command_reg | Command_resp | Event | Param_get | Param_set
  | Product_get | Product_request | Product_send | Telemetry | Text_event
  | Time_get ->
      false

let check_non_async_special ~scope (s : Ast.port_instance_special) =
  (match s.priority with
    | Some e ->
        [
          error ~sm_name:scope e.loc
            "priority not allowed on non-async special port";
        ]
    | None -> [])
  @
  match s.queue_full with
  | Some qf ->
      [
        error ~sm_name:scope qf.loc
          "queue full not allowed on non-async special port";
      ]
  | None -> []

(* Only a product recv port has an input kind, and it must. *)
let check_special_input_kind ~scope (s : Ast.port_instance_special) =
  (if Option.is_some s.input_kind && not (special_port_allows_input_kind s.kind)
   then
     [
       error ~sm_name:scope s.name.loc
         (Fmt.str "input kind not allowed on %s port"
            (string_of_special_port_kind s.kind));
     ]
   else [])
  @
  if Option.is_none s.input_kind && special_port_allows_input_kind s.kind then
    [
      error ~sm_name:scope s.name.loc
        (Fmt.str "%s port requires an input kind (sync, async, or guarded)"
           (string_of_special_port_kind s.kind));
    ]
  else []

let check_special_port_spec ~scope tu_env (comp : Ast.def_component)
    (s : Ast.port_instance_special) =
  let is_async = match s.input_kind with Some Async -> true | _ -> false in
  (if not is_async then check_non_async_special ~scope s else [])
  @ (match s.priority with
    | Some e -> check_numeric_expr ~scope tu_env e "special port priority"
    | None -> [])
  @ (if is_async && comp.kind = Passive then
       [
         error ~sm_name:scope s.name.loc
           (Fmt.str "async special port '%s' not allowed in passive component"
              s.name.data);
       ]
     else [])
  @ check_special_input_kind ~scope s

let check_constant_def ~scope tu_env comp_types comp_constants
    (c : Ast.def_constant) =
  let ids = Check_core.expr_ident_refs c.value in
  List.concat_map
    (fun (id : Ast.ident Ast.node) ->
      if
        (not (Hashtbl.mem comp_constants id.data))
        && (not (Hashtbl.mem comp_types id.data))
        && Option.is_none (SMap.find_opt id.data tu_env.constants)
      then
        [
          error ~sm_name:scope id.loc
            (Fmt.str "undefined constant '%s'" id.data);
        ]
      else [])
    ids

let check_sm_instance ~scope tu_env (comp : Ast.def_component)
    (smi : Ast.spec_state_machine_instance) =
  let sm_name = Ast.string_of_qual_ident smi.machine.data in
  let is_comp_local =
    List.exists
      (fun (ann : Ast.component_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_state_machine sm -> sm.name.data = sm_name
        | _ -> false)
      comp.members
  in
  (if is_comp_local then []
   else check_symbol_as_state_machine ~scope tu_env smi.machine)
  @ (match smi.priority with
    | Some e ->
        check_numeric_expr ~scope tu_env e "state machine instance priority"
    | None -> [])
  @
  if comp.kind = Passive then
    [
      error ~sm_name:scope smi.name.loc
        (Fmt.str "state machine instance '%s' not allowed in passive component"
           smi.name.data);
    ]
  else []

(* ── Telemetry limits ─────────────────────────────────────────────── *)

let string_of_limit_kind = function
  | Ast.Red -> "red"
  | Orange -> "orange"
  | Yellow -> "yellow"

(* Each level appears once in [limits]. *)
let check_duplicate_limits ~scope (limits : Ast.tlm_limit list) =
  let seen = Hashtbl.create 3 in
  List.filter_map
    (fun ((kind : Ast.limit_kind Ast.node), _) ->
      match Hashtbl.find_opt seen kind.data with
      | Some (prev : Ast.loc) ->
          Some
            (errorf ~sm_name:scope kind.loc
               "duplicate %s limit (first at %s:%d:%d)"
               (string_of_limit_kind kind.data)
               prev.file prev.line prev.col)
      | None ->
          Hashtbl.replace seen kind.data kind.loc;
          None)
    limits

(* A limit is numeric and converts to the type of its channel. *)
let check_limits ~scope tu_env (t : Ast.spec_tlm_channel) =
  check_duplicate_limits ~scope t.low
  @ check_duplicate_limits ~scope t.high
  @ List.concat_map
      (fun (_, e) ->
        match check_numeric_expr ~scope tu_env e "telemetry limit" with
        | [] -> check_converts ~scope tu_env e t.type_
        | diags -> diags)
      (t.low @ t.high)

(* ── Per-member dispatch ──────────────────────────────────────────── *)

let check_member ~scope ~loc tu_env (comp : Ast.def_component) comp_types
    comp_constants (member : Ast.component_member) =
  match member with
  | Ast.Spec_command cmd -> check_command_spec ~scope tu_env comp cmd
  | Ast.Spec_event ev -> check_event_spec ~scope ~loc tu_env ev
  | Ast.Spec_param p -> (
      (match p.default with
        | Some e -> check_converts ~scope tu_env e p.type_
        | None -> [])
      @ (match p.id with
        | Some e -> check_nonneg_id ~scope tu_env e "parameter ID"
        | None -> [])
      @ (match p.set_opcode with
        | Some e -> check_nonneg_id ~scope tu_env e "parameter set opcode"
        | None -> [])
      @
      match p.save_opcode with
      | Some e -> check_nonneg_id ~scope tu_env e "parameter save opcode"
      | None -> [])
  | Ast.Spec_tlm_channel t ->
      (match t.id with
        | Some e -> check_nonneg_id ~scope tu_env e "telemetry channel ID"
        | None -> [])
      @ (match t.format with
        | Some fmt -> check_format ~scope tu_env fmt [ t.type_ ]
        | None -> [])
      @ check_limits ~scope tu_env t
  | Ast.Spec_port_instance (General g) ->
      check_general_port_spec ~scope tu_env comp g
  | Ast.Spec_port_instance (Special s) ->
      check_special_port_spec ~scope tu_env comp s
  | Ast.Spec_internal_port ip ->
      (match ip.priority with
        | Some e -> check_numeric_expr ~scope tu_env e "internal port priority"
        | None -> [])
      @ check_internal_port_params ~scope ip
      @
      if comp.kind = Passive then
        [
          error ~sm_name:scope ip.name.loc
            (Fmt.str "internal port '%s' not allowed in passive component"
               ip.name.data);
        ]
      else []
  | Ast.Spec_container c -> (
      (match c.id with
        | Some e -> check_nonneg_id ~scope tu_env e "container ID"
        | None -> [])
      @
      match c.default_priority with
      | Some e -> check_nonneg_id ~scope tu_env e "container priority"
      | None -> [])
  | Ast.Spec_record r -> (
      match r.id with
      | Some e -> check_nonneg_id ~scope tu_env e "record ID"
      | None -> [])
  | Ast.Spec_sm_instance smi -> check_sm_instance ~scope tu_env comp smi
  | Ast.Def_array a ->
      check_default_refs ~scope tu_env comp_types comp_constants a.default
  | Ast.Def_enum e -> check_enum_def ~scope tu_env comp_types comp_constants e
  | Ast.Def_struct s ->
      check_default_refs ~scope tu_env comp_types comp_constants s.default
  | Ast.Def_constant c ->
      check_constant_def ~scope tu_env comp_types comp_constants c
  | _ -> []

(* ── Dictionary identifiers ───────────────────────────────────────── *)

type ids =
  | Opcode of int option
  | Param of { id : int option; set : int option; save : int option }
  | Id of int option

type sequence = Opcodes | Events | Params | Channels | Containers | Records

let dictionary eval members =
  let next = Hashtbl.create 8 in
  let take seq e =
    let id =
      match e with
      | Some e -> eval e
      | None -> Option.value (Hashtbl.find_opt next seq) ~default:(Some 0)
    in
    Hashtbl.replace next seq (Option.map succ id);
    id
  in
  List.filter_map
    (fun ann ->
      let m = (Ast.unannotate ann).Ast.data in
      let ids =
        match m with
        | Ast.Spec_command c -> Some (Opcode (take Opcodes c.opcode))
        | Ast.Spec_param p ->
            let id = take Params p.id in
            let set = take Opcodes p.set_opcode in
            let save = take Opcodes p.save_opcode in
            Some (Param { id; set; save })
        | Ast.Spec_event e -> Some (Id (take Events e.id))
        | Ast.Spec_tlm_channel t -> Some (Id (take Channels t.id))
        | Ast.Spec_container c -> Some (Id (take Containers c.id))
        | Ast.Spec_record r -> Some (Id (take Records r.id))
        | _ -> None
      in
      Option.map (fun ids -> (m, ids)) ids)
    members

let max_id eval members =
  List.fold_left
    (fun acc (_, ids) ->
      let ids =
        match ids with
        | Opcode id | Id id -> [ id ]
        | Param { id; set; save } -> [ id; set; save ]
      in
      List.fold_left
        (fun acc -> function
          | Some n -> Some (max n (Option.value acc ~default:n)) | None -> acc)
        acc ids)
    None (dictionary eval members)

(* The identifiers of [members], with what they number and where. *)
let numbered eval members =
  List.concat_map
    (fun (m, ids) ->
      match (m, ids) with
      | Ast.Spec_command c, Opcode op -> [ (Opcodes, c.name.loc, op) ]
      | Ast.Spec_param p, Param { id; set; save } ->
          let loc = p.name.loc in
          [ (Params, loc, id); (Opcodes, loc, set); (Opcodes, loc, save) ]
      | Ast.Spec_event e, Id id -> [ (Events, e.name.loc, id) ]
      | Ast.Spec_tlm_channel t, Id id -> [ (Channels, t.name.loc, id) ]
      | Ast.Spec_container c, Id id -> [ (Containers, c.name.loc, id) ]
      | Ast.Spec_record r, Id id -> [ (Records, r.name.loc, id) ]
      | _ -> [])
    (dictionary eval members)

let string_of_sequence = function
  | Opcodes -> "command opcode"
  | Events -> "event ID"
  | Params -> "parameter ID"
  | Channels -> "telemetry channel ID"
  | Containers -> "container ID"
  | Records -> "record ID"

let check_all_duplicate_ids ~scope tu_env members =
  let eval e =
    match eval_expr ~scope tu_env e with Int n, _ -> Some n | _ -> None
  in
  let seen = Hashtbl.create 16 in
  List.filter_map
    (fun (seq, loc, id) ->
      match id with
      | None -> None
      | Some id -> (
          match Hashtbl.find_opt seen (seq, id) with
          | Some (prev : Ast.loc) ->
              Some
                (errorf ~sm_name:scope loc
                   "duplicate %s 0x%X (first at %s:%d:%d)"
                   (string_of_sequence seq) id prev.file prev.line prev.col)
          | None ->
              Hashtbl.replace seen (seq, id) loc;
              None))
    (numbered eval members)

(* ── Duplicate special ports ──────────────────────────────────────── *)

let check_duplicate_special_ports ~scope members =
  let seen = Hashtbl.create 8 in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_instance (Special s) ->
          let kind_str = string_of_special_port_kind s.kind in
          let diags =
            match Hashtbl.find_opt seen kind_str with
            | Some (prev_loc : Ast.loc) ->
                [
                  error ~sm_name:scope s.name.loc
                    (Fmt.str "duplicate %s port (first at %s:%d:%d)" kind_str
                       prev_loc.Ast.file prev_loc.line prev_loc.col);
                ]
            | None -> []
          in
          Hashtbl.replace seen kind_str s.name.loc;
          diags
      | _ -> [])
    members

(* ── Import constraint checks ─────────────────────────────────────── *)

let check_passive_async_imports ~scope tu_env (comp : Ast.def_component) =
  if comp.kind <> Passive then []
  else
    List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Spec_import_interface qi -> (
            let name = Ast.string_of_qual_ident qi.data in
            match interface tu_env qi.data with
            | Some intf ->
                if interface_has_async_input_deep tu_env SSet.empty intf then
                  [
                    error ~sm_name:scope qi.loc
                      (Fmt.str
                         "passive component '%s' imports interface '%s' which \
                          has async input ports"
                         comp.name.data name);
                  ]
                else []
            | None -> [])
        | _ -> [])
      comp.members

let check_import_port_conflicts ~scope tu_env (comp : Ast.def_component) =
  let comp_ports = Hashtbl.create 8 in
  List.iter
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_instance (General g) ->
          Hashtbl.replace comp_ports g.name.data g.name.loc
      | Ast.Spec_port_instance (Special s) ->
          Hashtbl.replace comp_ports s.name.data s.name.loc
      | _ -> ())
    comp.members;
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_import_interface qi ->
          let name = Ast.string_of_qual_ident qi.data in
          List.filter_map
            (fun (_, (p : Ast.spec_port_instance)) ->
              let port =
                match p with General g -> g.name | Special s -> s.name
              in
              match Hashtbl.find_opt comp_ports port.data with
              | Some (prev_loc : Ast.loc) ->
                  Some
                    (errorf ~sm_name:scope qi.loc
                       "import '%s' introduces port '%s' which conflicts with \
                        existing port at %s:%d:%d"
                       name port.data prev_loc.file prev_loc.line prev_loc.col)
              | None ->
                  Hashtbl.replace comp_ports port.data qi.loc;
                  None)
            (Topology.interface_ports tu_env qi)
      | _ -> [])
    comp.members

let check_duplicate_interface_imports ~scope (comp : Ast.def_component) =
  let seen = Hashtbl.create 4 in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_import_interface qi ->
          let name = Ast.string_of_qual_ident qi.data in
          let diags =
            match Hashtbl.find_opt seen name with
            | Some (prev_loc : Ast.loc) ->
                [
                  error ~sm_name:scope qi.loc
                    (Fmt.str
                       "duplicate interface import '%s' (first at %s:%d:%d)"
                       name prev_loc.Ast.file prev_loc.line prev_loc.col);
                ]
            | None -> []
          in
          Hashtbl.replace seen name qi.loc;
          diags
      | _ -> [])
    comp.members

let check_interface_imports ~scope tu_env (comp : Ast.def_component) =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_import_interface qi ->
          check_symbol_as_interface ~scope tu_env qi
      | _ -> [])
    comp.members

let check_import_constraints ~scope tu_env (comp : Ast.def_component) =
  check_interface_imports ~scope tu_env comp
  @ check_passive_async_imports ~scope tu_env comp
  @ check_import_port_conflicts ~scope tu_env comp
  @ check_duplicate_interface_imports ~scope comp

(* ── Port matching checks ─────────────────────────────────────────── *)

let check_single_port_match ~scope port_names port_sizes
    (pm : Ast.spec_port_matching) =
  let p1 = pm.port1 in
  let p2 = pm.port2 in
  let same =
    if p1.data = p2.data then
      [
        error ~sm_name:scope p2.loc
          (Fmt.str "port matching: '%s' matched with itself" p1.data);
      ]
    else []
  in
  let undef1 =
    if not (Hashtbl.mem port_names p1.data) then
      [
        error ~sm_name:scope p1.loc
          (Fmt.str "port matching: '%s' is not a port instance" p1.data);
      ]
    else []
  in
  let undef2 =
    if not (Hashtbl.mem port_names p2.data) then
      [
        error ~sm_name:scope p2.loc
          (Fmt.str "port matching: '%s' is not a port instance" p2.data);
      ]
    else []
  in
  let size_mismatch =
    if Hashtbl.mem port_names p1.data && Hashtbl.mem port_names p2.data then
      match
        ( Hashtbl.find_opt port_sizes p1.data,
          Hashtbl.find_opt port_sizes p2.data )
      with
      | Some (Some s1), Some (Some s2) when s1 <> s2 ->
          [
            error ~sm_name:scope p2.loc
              (Fmt.str "port matching: '%s' has size %d but '%s' has size %d"
                 p1.data s1 p2.data s2);
          ]
      | _ -> []
    else []
  in
  same @ undef1 @ undef2 @ size_mismatch

let check_port_matching ~scope tu_env (comp : Ast.def_component) =
  let port_names = Hashtbl.create 8 in
  let port_sizes = Hashtbl.create 8 in
  List.iter
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_instance (General g) ->
          Hashtbl.replace port_names g.name.data g.name.loc;
          let size =
            match g.size with
            | Some e -> (
                let v, _ = eval_expr ~scope tu_env e in
                match v with Int n -> Some n | _ -> None)
            | None -> None
          in
          Hashtbl.replace port_sizes g.name.data size
      | _ -> ())
    comp.members;
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_matching pm ->
          check_single_port_match ~scope port_names port_sizes pm
      | _ -> [])
    comp.members

(* ── Displayability checks for component members ─────────────────── *)

let check_displayable_params ~scope tu_env what (params : Ast.formal_param_list)
    =
  List.filter_map
    (fun ann ->
      let fp : Ast.formal_param = (Ast.unannotate ann).Ast.data in
      if displayable tu_env fp.type_.data then None
      else
        Some
          (errorf ~sm_name:scope fp.name.loc
             "%s parameter '%s' type is not displayable" what fp.name.data))
    params

let check_displayable_members ~scope tu_env (comp : Ast.def_component) =
  let check what (name : Ast.ident Ast.node) (tn : Ast.type_name Ast.node) =
    if displayable tu_env tn.data then []
    else
      [
        errorf ~sm_name:scope name.loc "%s '%s' type is not displayable" what
          name.data;
      ]
  in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_command cmd ->
          check_displayable_params ~scope tu_env "command" cmd.params
      | Ast.Spec_event ev ->
          check_displayable_params ~scope tu_env "event" ev.params
      | Ast.Spec_param p -> check "parameter" p.name p.type_
      | Ast.Spec_record r -> check "product record" r.name r.type_
      | Ast.Spec_tlm_channel t -> check "telemetry channel" t.name t.type_
      | _ -> [])
    comp.members

(* ── Component definition check ───────────────────────────────────── *)

let check_component ~scope tu_env (comp : Ast.def_component) =
  let comp_types, comp_constants = build_comp_types comp in
  let resolved = Topology.resolve_component tu_env comp in
  let inside = enter_module tu_env comp.name.data in
  check_port_requirements ~scope resolved
  @ List.concat_map
      (fun ann ->
        let n = Ast.unannotate ann in
        check_member ~scope ~loc:n.Ast.loc inside comp comp_types comp_constants
          n.Ast.data)
      comp.members
  @ check_all_duplicate_ids ~scope inside comp.members
  @ check_duplicate_special_ports ~scope comp.members
  @ check_import_constraints ~scope tu_env comp
  @ check_port_matching ~scope tu_env resolved
  @ check_displayable_members ~scope inside comp

(* ── Port definition checks ───────────────────────────────────────── *)

let check_port_def ~scope (p : Ast.def_port) =
  let diags = ref [] in
  let add_all ds = diags := List.rev_append ds !diags in
  let seen = Hashtbl.create 8 in
  List.iter
    (fun ann ->
      let fp : Ast.formal_param = (Ast.unannotate ann).Ast.data in
      let name = fp.name.data in
      match Hashtbl.find_opt seen name with
      | Some (prev_loc : Ast.loc) ->
          add_all
            [
              error ~sm_name:scope fp.name.loc
                (Fmt.str "duplicate parameter '%s' (first at %s:%d:%d)" name
                   prev_loc.Ast.file prev_loc.line prev_loc.col);
            ]
      | None -> Hashtbl.replace seen name fp.name.loc)
    p.params;
  List.rev !diags

(* ── Interface checks ──────────────────────────────────────────────── *)

let check_intf_duplicate_ports ~scope (intf : Ast.def_interface) =
  let seen = Hashtbl.create 8 in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Port_instance (General g) ->
          let name = g.name.data in
          let diags =
            match Hashtbl.find_opt seen name with
            | Some (prev_loc : Ast.loc) ->
                [
                  error ~sm_name:scope g.name.loc
                    (Fmt.str "duplicate port '%s' (first at %s:%d:%d)" name
                       prev_loc.Ast.file prev_loc.line prev_loc.col);
                ]
            | None -> []
          in
          Hashtbl.replace seen name g.name.loc;
          diags
      | Ast.Port_instance (Special s) ->
          let name = s.name.data in
          let diags =
            match Hashtbl.find_opt seen name with
            | Some (prev_loc : Ast.loc) ->
                [
                  error ~sm_name:scope s.name.loc
                    (Fmt.str "duplicate port '%s' (first at %s:%d:%d)" name
                       prev_loc.Ast.file prev_loc.line prev_loc.col);
                ]
            | None -> []
          in
          Hashtbl.replace seen name s.name.loc;
          diags
      | _ -> [])
    intf.members

let check_interface ~scope tu_env (intf : Ast.def_interface) =
  check_intf_duplicate_ports ~scope intf
  @ List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Port_instance (General g) -> (
            match g.port with
            | Some qi -> check_symbol_as_port ~scope tu_env qi
            | None -> [])
        | Ast.Import qi -> check_symbol_as_interface ~scope tu_env qi
        | _ -> [])
      intf.members
  @ (let seen = Hashtbl.create 4 in
     List.concat_map
       (fun ann ->
         match (Ast.unannotate ann).Ast.data with
         | Ast.Import qi ->
             let name = Ast.string_of_qual_ident qi.data in
             let diags =
               match Hashtbl.find_opt seen name with
               | Some (prev_loc : Ast.loc) ->
                   [
                     error ~sm_name:scope qi.loc
                       (Fmt.str
                          "duplicate interface import '%s' (first at %s:%d:%d)"
                          name prev_loc.Ast.file prev_loc.line prev_loc.col);
                   ]
               | None -> []
             in
             Hashtbl.replace seen name qi.loc;
             diags
         | _ -> [])
       intf.members)
  @ List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Import qi ->
            let name = Ast.string_of_qual_ident qi.data in
            if name = intf.name.data then
              [
                error ~sm_name:scope qi.loc
                  (Fmt.str "interface '%s' imports itself" name);
              ]
            else []
        | _ -> [])
      intf.members

(* ── Entry point ───────────────────────────────────────────────────── *)

let run ~scope tu_env members =
  let rec walk ~scope env members =
    List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_component c ->
            let s = scope ^ "." ^ c.name.data in
            check_component ~scope:s env c
        | Ast.Def_module m ->
            let s = scope ^ "." ^ m.name.data in
            let sub = enter_module env m.name.data in
            walk ~scope:s sub m.members
        | Ast.Def_port p -> check_port_def ~scope p
        | Ast.Def_interface i -> check_interface ~scope env i
        | _ -> [])
      members
  in
  walk ~scope tu_env members
