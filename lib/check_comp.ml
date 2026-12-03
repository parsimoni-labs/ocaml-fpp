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

let check_command_port_reqs ~scope (comp : Ast.def_component) =
  if not (has_commands comp) then []
  else
    let missing kind port_name =
      if not (has_special_port kind comp) then
        [
          error ~sm_name:scope comp.name.loc
            (Fmt.str "component '%s' has commands but no %s port" comp.name.data
               port_name);
        ]
      else []
    in
    missing Command_recv "command recv"
    @ missing Command_reg "command reg"
    @ missing Command_resp "command resp"

let check_param_port_reqs ~scope (comp : Ast.def_component) =
  if not (has_params comp) then []
  else
    let missing kind port_name =
      if not (has_special_port kind comp) then
        [
          error ~sm_name:scope comp.name.loc
            (Fmt.str "component '%s' has parameters but no %s port"
               comp.name.data port_name);
        ]
      else []
    in
    missing Param_get "param get" @ missing Param_set "param set"

let check_event_port_reqs ~scope (comp : Ast.def_component) =
  if has_events comp && not (has_special_port Event comp) then
    [
      error ~sm_name:scope comp.name.loc
        (Fmt.str "component '%s' has events but no event port" comp.name.data);
    ]
  else []

let check_telemetry_port_reqs ~scope (comp : Ast.def_component) =
  if has_telemetry comp && not (has_special_port Telemetry comp) then
    [
      error ~sm_name:scope comp.name.loc
        (Fmt.str "component '%s' has telemetry but no telemetry port"
           comp.name.data);
    ]
  else []

(* [comp_errors ~scope comp fmt] is the error [fmt] about [comp]. *)
let comp_errors ~scope (comp : Ast.def_component) fmt =
  Fmt.kstr (fun msg -> [ error ~sm_name:scope comp.name.loc msg ]) fmt

(* As fpp-check: a component with containers or records sends its products and
   gets their buffers, synchronously (get) or not (request, answered on recv). *)
let check_product_ports ~scope (comp : Ast.def_component) =
  let err fmt = comp_errors ~scope comp fmt in
  let name = comp.name.data in
  let has kind = has_special_port kind comp in
  let dp = has_containers comp || has_records comp in
  (if dp && not (has Product_get || has Product_request) then
     err "component '%s' has data products but no product get or request port"
       name
   else [])
  @ (if dp && not (has Product_send) then
       err "component '%s' has data products but no product send port" name
     else [])
  @
  if has Product_request && not (has Product_recv) then
    err "component '%s' has a product request port but no product recv port"
      name
  else []

(* A component with containers has records, and the converse. *)
let check_containers_and_records ~scope (comp : Ast.def_component) =
  let err fmt = comp_errors ~scope comp fmt in
  let name = comp.name.data in
  let containers = has_containers comp and records = has_records comp in
  (if containers && not records then
     err "component '%s' has containers but no records" name
   else [])
  @
  if records && not containers then
    err "component '%s' has records but no containers" name
  else []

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
  @ check_command_port_reqs ~scope comp
  @ check_event_port_reqs ~scope comp
  @ check_param_port_reqs ~scope comp
  @ check_telemetry_port_reqs ~scope comp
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
  add_all (check_command_params ~scope cmd);
  List.rev !diags

let check_event_spec ~scope tu_env (ev : Ast.spec_event) =
  let diags = ref [] in
  let add_all ds = diags := List.rev_append ds !diags in
  (match ev.id with
  | Some e -> add_all (check_nonneg_id ~scope tu_env e "event ID")
  | None -> ());
  let n_params = List.length ev.params in
  let n_repls = count_format_repls ev.format.data in
  if n_repls <> n_params then
    add_all
      [
        error ~sm_name:scope ev.format.loc
          (Fmt.str
             "event '%s' format string has %d replacement%s but %d parameter%s"
             ev.name.data n_repls
             (if n_repls <> 1 then "s" else "")
             n_params
             (if n_params <> 1 then "s" else ""));
      ];
  (match ev.throttle with
  | Some t -> (
      add_all (check_numeric_expr ~scope tu_env t.count "throttle count");
      (match t.every with
      | Some e ->
          add_all (check_numeric_expr ~scope tu_env e "throttle interval")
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
          add_all
            [
              error ~sm_name:scope t.count.loc "throttle count must be positive";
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

let is_undef_in_comp ~scope tu_env comp_types name
    (qi : Ast.qual_ident Ast.node) =
  if
    (not (Hashtbl.mem comp_types name))
    && (not (Check_core.is_builtin_type name))
    && Option.is_none (resolve_symbol tu_env qi.data)
  then [ error ~sm_name:scope qi.loc (Fmt.str "undefined type '%s'" name) ]
  else []

let qual_ident_name (qi : Ast.qual_ident) =
  match qi with
  | Ast.Unqualified id -> id.data
  | _ -> Ast.string_of_qual_ident qi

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

let check_array_def ~scope tu_env comp_types comp_constants (a : Ast.def_array)
    =
  let diags = ref [] in
  let add_all ds = diags := List.rev_append ds !diags in
  (match a.elt_type.data with
  | Ast.Qual qi ->
      add_all
        (is_undef_in_comp ~scope tu_env comp_types (qual_ident_name qi.data) qi)
  | _ -> ());
  (match a.format with
  | Some fmt ->
      if not (is_numeric_type a.elt_type.data) then
        let is_alias_numeric =
          match a.elt_type.data with
          | Ast.Qual qi -> (
              let name = qual_ident_name qi.data in
              match Hashtbl.mem comp_types name with
              | true -> false
              | false -> false)
          | _ -> false
        in
        if not is_alias_numeric then
          add_all
            [
              error ~sm_name:scope fmt.loc
                (Fmt.str "format specifier on non-numeric array '%s'"
                   a.name.data);
            ]
  | None -> ());
  (match a.default with
  | Some e ->
      add_all (check_expr ~scope tu_env e);
      let v, _ = eval_expr ~scope tu_env e in
      (match v with
      | String _ ->
          add_all
            [
              error ~sm_name:scope e.loc
                (Fmt.str
                   "array '%s' default must be an array expression, got string"
                   a.name.data);
            ]
      | _ -> ());
      add_all (check_undef_refs ~scope tu_env comp_types comp_constants e)
  | None -> ());
  List.rev !diags

let check_enum_def ~scope tu_env comp_types comp_constants (e : Ast.def_enum) =
  let diags = ref [] in
  let add_all ds = diags := List.rev_append ds !diags in
  (match e.type_ with
  | Some t -> (
      match t.data with
      | Ast.Qual qi ->
          add_all
            (is_undef_in_comp ~scope tu_env comp_types (qual_ident_name qi.data)
               qi)
      | _ -> ())
  | None -> ());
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
  (match e.default with
  | Some d -> (
      add_all (check_expr ~scope tu_env d);
      let v, _ = eval_expr ~scope tu_env d in
      match v with
      | String _ ->
          add_all
            [
              error ~sm_name:scope d.loc
                "enum default must be a numeric expression";
            ]
      | _ -> ())
  | None -> ());
  List.rev !diags

let check_struct_def ~scope tu_env comp_types comp_constants
    (s : Ast.def_struct) =
  let diags = ref [] in
  let add_all ds = diags := List.rev_append ds !diags in
  List.iter
    (fun ann ->
      let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
      match m.type_.data with
      | Ast.Qual qi ->
          add_all
            (is_undef_in_comp ~scope tu_env comp_types (qual_ident_name qi.data)
               qi)
      | _ -> ())
    s.members;
  List.iter
    (fun ann ->
      let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
      match m.format with
      | Some fmt ->
          if not (is_numeric_type m.type_.data) then
            add_all
              [
                error ~sm_name:scope fmt.loc
                  (Fmt.str "format specifier on non-numeric member '%s'"
                     m.name.data);
              ]
      | None -> ())
    s.members;
  (match s.default with
  | Some e ->
      add_all (check_expr ~scope tu_env e);
      (match e.data with
      | Ast.Struct ms ->
          let known =
            List.map
              (fun ann ->
                let m : Ast.struct_type_member =
                  (Ast.unannotate ann).Ast.data
                in
                m.name.data)
              s.members
          in
          List.iter
            (fun (m : Ast.struct_member Ast.node) ->
              if not (List.mem m.data.name.data known) then
                add_all
                  [
                    error ~sm_name:scope m.data.name.loc
                      (Fmt.str "unknown member '%s' in struct '%s' default"
                         m.data.name.data s.name.data);
                  ])
            ms
      | _ -> ());
      add_all (check_undef_refs ~scope tu_env comp_types comp_constants e)
  | None -> ());
  List.rev !diags

(* ── Special port and constant helpers ────────────────────────────── *)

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

let resolve_fw_port tu_env fw_name =
  match String.split_on_char '.' fw_name with
  | [ modname; portname ] -> (
      match SMap.find_opt modname tu_env.modules with
      | Some sub -> SMap.mem portname sub.port_defs
      | None -> false)
  | _ -> false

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

(* The framework port type of a special port is defined. *)
let check_special_port_type ~scope tu_env (s : Ast.port_instance_special) =
  let fw_name = special_port_type s.kind in
  if not (resolve_fw_port tu_env fw_name) then
    [
      error ~sm_name:scope s.name.loc
        (Fmt.str "undefined port %s (required for %s port)" fw_name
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
  @ check_special_port_type ~scope tu_env s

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

(* ── Per-member dispatch ──────────────────────────────────────────── *)

let check_member ~scope tu_env (comp : Ast.def_component) comp_types
    comp_constants (member : Ast.component_member) =
  match member with
  | Ast.Spec_command cmd -> check_command_spec ~scope tu_env comp cmd
  | Ast.Spec_event ev -> check_event_spec ~scope tu_env ev
  | Ast.Spec_param p -> (
      (match p.id with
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
      @ List.concat_map
          (fun (_, e) -> check_numeric_expr ~scope tu_env e "telemetry limit")
          (t.low @ t.high)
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
      | Some e -> check_numeric_expr ~scope tu_env e "container priority"
      | None -> [])
  | Ast.Spec_record r -> (
      match r.id with
      | Some e -> check_nonneg_id ~scope tu_env e "record ID"
      | None -> [])
  | Ast.Spec_sm_instance smi -> check_sm_instance ~scope tu_env comp smi
  | Ast.Def_array a -> check_array_def ~scope tu_env comp_types comp_constants a
  | Ast.Def_enum e -> check_enum_def ~scope tu_env comp_types comp_constants e
  | Ast.Def_struct s ->
      check_struct_def ~scope tu_env comp_types comp_constants s
  | Ast.Def_constant c ->
      check_constant_def ~scope tu_env comp_types comp_constants c
  | _ -> []

(* ── Duplicate numbered ID detection ──────────────────────────────── *)

let check_duplicate_numbered_ids ~scope tu_env ~kind members
    ~(extract :
       Ast.component_member -> (Ast.loc * Ast.expr Ast.node option) option) =
  let tbl = Hashtbl.create 8 in
  let idx = ref 0 in
  let diags = ref [] in
  List.iter
    (fun ann ->
      match extract (Ast.unannotate ann).Ast.data with
      | Some (name_loc, id_opt) ->
          let id =
            match id_opt with
            | Some e -> (
                let v, _ = eval_expr ~scope tu_env e in
                match v with Int n -> n | _ -> -1 - !idx)
            | None -> -1 - !idx
          in
          (match Hashtbl.find_opt tbl id with
          | Some (prev_loc : Ast.loc) when id >= 0 ->
              diags :=
                error ~sm_name:scope name_loc
                  (Fmt.str "duplicate %s 0x%X (first at %s:%d:%d)" kind id
                     prev_loc.Ast.file prev_loc.line prev_loc.col)
                :: !diags
          | _ -> Hashtbl.replace tbl id name_loc);
          incr idx
      | None -> ())
    members;
  List.rev !diags

let check_all_duplicate_ids ~scope tu_env members =
  check_duplicate_numbered_ids ~scope tu_env ~kind:"command opcode" members
    ~extract:(function
    | Ast.Spec_command cmd -> Some (cmd.name.loc, cmd.opcode)
    | _ -> None)
  @ check_duplicate_numbered_ids ~scope tu_env ~kind:"event ID" members
      ~extract:(function
      | Ast.Spec_event ev -> Some (ev.name.loc, ev.id)
      | _ -> None)
  @ check_duplicate_numbered_ids ~scope tu_env ~kind:"parameter ID" members
      ~extract:(function
      | Ast.Spec_param p -> Some (p.name.loc, p.id)
      | _ -> None)
  @ check_duplicate_numbered_ids ~scope tu_env ~kind:"telemetry channel ID"
      members ~extract:(function
      | Ast.Spec_tlm_channel t -> Some (t.name.loc, t.id)
      | _ -> None)
  @ check_duplicate_numbered_ids ~scope tu_env ~kind:"container ID" members
      ~extract:(function
      | Ast.Spec_container c -> Some (c.name.loc, c.id)
      | _ -> None)
  @ check_duplicate_numbered_ids ~scope tu_env ~kind:"record ID" members
      ~extract:(function
      | Ast.Spec_record r -> Some (r.name.loc, r.id)
      | _ -> None)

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

let check_import_constraints ~scope tu_env (comp : Ast.def_component) =
  check_passive_async_imports ~scope tu_env comp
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

let is_displayable_in_comp ~tu_members (comp : Ast.def_component)
    (tn : Ast.type_name) =
  match tn with
  | Ast.Bool | Ast.Int _ | Ast.Float _ | Ast.String _ -> true
  | Ast.Qual qi ->
      let name = Ast.string_of_qual_ident qi.data in
      let is_comp_abstract =
        List.exists
          (fun (ann : Ast.component_member Ast.node Ast.annotated) ->
            match (Ast.unannotate ann).Ast.data with
            | Ast.Def_abs_type t -> t.name.data = name
            | _ -> false)
          comp.members
      in
      if is_comp_abstract then false
      else Check_def.is_type_displayable tu_members tn

let check_displayable_members ~scope ~tu_members (comp : Ast.def_component) =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_command cmd ->
          List.concat_map
            (fun ann ->
              let fp : Ast.formal_param = (Ast.unannotate ann).Ast.data in
              if not (is_displayable_in_comp ~tu_members comp fp.type_.data)
              then
                [
                  error ~sm_name:scope fp.name.loc
                    (Fmt.str "command parameter '%s' type is not displayable"
                       fp.name.data);
                ]
              else [])
            cmd.params
      | Ast.Spec_record r ->
          if not (is_displayable_in_comp ~tu_members comp r.type_.data) then
            [
              error ~sm_name:scope r.name.loc
                (Fmt.str "product record '%s' type is not displayable"
                   r.name.data);
            ]
          else []
      | Ast.Spec_tlm_channel t ->
          if not (is_displayable_in_comp ~tu_members comp t.type_.data) then
            [
              error ~sm_name:scope t.name.loc
                (Fmt.str "telemetry channel '%s' type is not displayable"
                   t.name.data);
            ]
          else []
      | _ -> [])
    comp.members

(* ── Component definition check ───────────────────────────────────── *)

let check_component ~scope ~tu_members tu_env (comp : Ast.def_component) =
  let comp_types, comp_constants = build_comp_types comp in
  let resolved = Topology.resolve_component tu_env comp in
  check_port_requirements ~scope resolved
  @ List.concat_map
      (fun ann ->
        check_member ~scope tu_env comp comp_types comp_constants
          (Ast.unannotate ann).Ast.data)
      comp.members
  @ check_all_duplicate_ids ~scope tu_env comp.members
  @ check_duplicate_special_ports ~scope comp.members
  @ check_import_constraints ~scope tu_env comp
  @ check_port_matching ~scope tu_env resolved
  @ check_displayable_members ~scope ~tu_members comp

(* ── Port definition checks ───────────────────────────────────────── *)

let check_port_def ~scope tu_env (p : Ast.def_port) =
  let diags = ref [] in
  let add_all ds = diags := List.rev_append ds !diags in
  List.iter
    (fun ann ->
      let fp : Ast.formal_param = (Ast.unannotate ann).Ast.data in
      add_all (check_type_name ~scope tu_env fp.type_))
    p.params;
  (match p.return with
  | Some t -> add_all (check_type_name ~scope tu_env t)
  | None -> ());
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
            check_component ~scope:s ~tu_members:members env c
        | Ast.Def_module m ->
            let s = scope ^ "." ^ m.name.data in
            let sub = enter_module env m.name.data in
            walk ~scope:s sub m.members
        | Ast.Def_port p -> check_port_def ~scope env p
        | Ast.Def_interface i -> check_interface ~scope env i
        | _ -> [])
      members
  in
  walk ~scope tu_env members
