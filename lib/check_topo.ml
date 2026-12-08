(** Component instance and topology validation.

    Validates component instances (property requirements by component kind),
    instance ID conflicts, and topology members (imports, connection patterns,
    instance references). This module is internal to the [fpp] library. *)

open Check_env
open Check_tu_env

(* ── Component instance property helpers ──────────────────────────── *)

let check_inst_requires ~scope (i : Ast.def_component_instance) kind_str field
    field_name =
  if Option.is_none field then
    [
      error ~sm_name:scope i.name.loc
        (Fmt.str "%s component instance '%s' requires %s" kind_str i.name.data
           field_name);
    ]
  else []

let check_inst_forbids ~scope (i : Ast.def_component_instance) kind_str
    (field : Ast.expr Ast.node option) field_name =
  match field with
  | Some e ->
      [
        error ~sm_name:scope e.loc
          (Fmt.str "%s component instance '%s' cannot have %s" kind_str
             i.name.data field_name);
      ]
  | None -> []

let check_kind_props ~scope (i : Ast.def_component_instance)
    (kind : Ast.component_kind) =
  match kind with
  | Active -> check_inst_requires ~scope i "active" i.queue_size "queue size"
  | Queued ->
      check_inst_requires ~scope i "queued" i.queue_size "queue size"
      @ check_inst_forbids ~scope i "queued" i.stack_size "stack size"
      @ check_inst_forbids ~scope i "queued" i.priority "priority"
      @ check_inst_forbids ~scope i "queued" i.cpu "cpu"
  | Passive ->
      check_inst_forbids ~scope i "passive" i.queue_size "queue size"
      @ check_inst_forbids ~scope i "passive" i.stack_size "stack size"
      @ check_inst_forbids ~scope i "passive" i.priority "priority"
      @ check_inst_forbids ~scope i "passive" i.cpu "cpu"

let check_base_id ~scope tu_env (i : Ast.def_component_instance) =
  let base_val, base_diags = eval_expr ~scope tu_env i.base_id in
  let range_diags =
    match base_val with
    | Int n when n < 0 ->
        [
          error ~sm_name:scope i.base_id.loc
            (Fmt.str "component instance '%s' has negative base ID %d"
               i.name.data n);
        ]
    | Int n when n > 0xFFFF_FFFF ->
        [
          error ~sm_name:scope i.base_id.loc
            (Fmt.str
               "component instance '%s' has base ID 0x%X exceeding maximum"
               i.name.data n);
        ]
    | _ -> []
  in
  base_diags @ range_diags

(* ── Init phase helpers ────────────────────────────────────────────── *)

let check_duplicate_init_phases ~scope tu_env init_specs =
  let seen = Hashtbl.create 4 in
  List.concat_map
    (fun ann ->
      let si : Ast.spec_init = (Ast.unannotate ann).Ast.data in
      let v, d = eval_expr ~scope tu_env si.phase in
      let dup =
        match v with
        | Int n -> (
            match Hashtbl.find_opt seen n with
            | Some (prev_loc : Ast.loc) ->
                [
                  error ~sm_name:scope si.phase.loc
                    (Fmt.str "duplicate init phase %d (first at %s:%d:%d)" n
                       prev_loc.Ast.file prev_loc.line prev_loc.col);
                ]
            | None ->
                Hashtbl.replace seen n si.phase.loc;
                [])
        | _ -> []
      in
      d @ dup)
    init_specs

let check_init_phase_validity ~scope tu_env init_specs =
  List.concat_map
    (fun ann ->
      let si : Ast.spec_init = (Ast.unannotate ann).Ast.data in
      let nonneg = check_nonneg_id ~scope tu_env si.phase "init phase" in
      let undef =
        match si.phase.data with
        | Ast.Ident id ->
            if
              Option.is_none (SMap.find_opt id.data tu_env.constants)
              && Option.is_none (resolve_symbol tu_env (Ast.Unqualified id))
            then
              [
                error ~sm_name:scope id.loc
                  (Fmt.str "undefined symbol '%s'" id.data);
              ]
            else []
        | _ -> []
      in
      nonneg @ undef)
    init_specs

(* ── Component instance checks ─────────────────────────────────────── *)

let check_component_instance ~scope tu_env (i : Ast.def_component_instance) =
  let comp_diags =
    match component tu_env i.component with
    | None ->
        [
          error ~sm_name:scope i.component.loc
            (Fmt.str "undefined component '%s'"
               (Ast.string_of_qual_ident i.component.data));
        ]
    | Some comp -> check_kind_props ~scope i comp.kind
  in
  let phase_diags = check_duplicate_init_phases ~scope tu_env i.init in
  let phase_nonneg = check_init_phase_validity ~scope tu_env i.init in
  comp_diags @ check_base_id ~scope tu_env i @ phase_diags @ phase_nonneg

(* ── Instance ID conflict checks ───────────────────────────────────── *)

(* The largest identifier of the component of [i], relative to its base. *)
let instance_max_id ~scope tu_env (i : Ast.def_component_instance) =
  match find tu_env (fun env -> env.components) i.component.data with
  | None -> None
  | Some (cenv, comp) ->
      let env = enter_module cenv comp.name.data in
      let eval e =
        match eval_expr ~scope env e with Int n, _ -> Some n | _ -> None
      in
      Check_comp.max_id eval comp.members

(** [id_range_conflicts ~scope prev (i, bi, max_i)] is an error for each
    instance of [prev] whose ID range contains the base ID [bi] of [i] or, when
    there is none, whose base ID is in the ID range of [i], from [bi] to
    [bi + max_i]. *)
let id_range_conflicts ~scope prev ((i : Ast.def_component_instance), bi, max_i)
    =
  let in_range b = function
    | Some m -> fun x -> x >= b && x <= b + m
    | None -> fun _ -> false
  in
  let base_in_range =
    List.filter_map
      (fun ((jj : Ast.def_component_instance), bj, max_j) ->
        if in_range bj max_j bi then
          Some
            (errorf ~sm_name:scope i.name.loc
               "component instance '%s' base ID 0x%X conflicts with '%s' (at \
                %s:%d:%d)"
               i.name.data bi jj.name.data jj.name.loc.Ast.file jj.name.loc.line
               jj.name.loc.col)
        else None)
      prev
  in
  let range_has_base =
    match max_i with
    | Some m when base_in_range = [] ->
        List.filter_map
          (fun ((jj : Ast.def_component_instance), bj, _) ->
            if in_range bi max_i bj then
              Some
                (errorf ~sm_name:scope i.name.loc
                   "component instance '%s' ID range [0x%X, 0x%X] conflicts \
                    with '%s' (at %s:%d:%d)"
                   i.name.data bi (bi + m) jj.name.data jj.name.loc.Ast.file
                   jj.name.loc.line jj.name.loc.col)
            else None)
          prev
    | _ -> []
  in
  base_in_range @ range_has_base

let check_instance_id_conflicts ~scope tu_env members =
  let instances =
    List.filter_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_component_instance i ->
            let base_id =
              let v, _ = eval_expr ~scope tu_env i.base_id in
              match v with Int n -> Some n | _ -> None
            in
            Some (i, base_id, instance_max_id ~scope tu_env i)
        | _ -> None)
      members
  in
  let prev = ref [] in
  List.concat_map
    (fun (i, base_opt, max_i) ->
      match base_opt with
      | Some bi ->
          let diags = id_range_conflicts ~scope !prev (i, bi, max_i) in
          prev := (i, bi, max_i) :: !prev;
          diags
      | None -> [])
    instances

(* ── Topology checks ──────────────────────────────────────────────── *)

(* A topology may contain a topology, but not a deployment topology. *)
let check_not_deployment ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  match resolve_symbol ~want:[ Instance; Topology ] tu_env qi.data with
  | Some (Topology, _) -> (
      match find tu_env (fun env -> env.topologies) qi.data with
      | Some (_, t) when t.deployment ->
          [
            errorf ~sm_name:scope qi.loc
              "invalid use of symbol '%s': use of deployment topology is not \
               allowed here"
              (Ast.string_of_qual_ident qi.data);
          ]
      | _ -> [])
  | _ -> []

let check_member_refs ~scope tu_env members =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Comp_instance ci -> (
          match check_symbol_as_instance ~scope tu_env ci.instance with
          | [] -> check_not_deployment ~scope tu_env ci.instance
          | diags -> diags)
      | Ast.Top_import qi -> check_symbol_as_topology ~scope tu_env qi
      | _ -> [])
    members

let check_duplicate_topo_instances ~scope members =
  let seen = Hashtbl.create 8 in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Comp_instance ci -> (
          let name = Ast.string_of_qual_ident ci.instance.data in
          match Hashtbl.find_opt seen name with
          | Some (prev_loc : Ast.loc) ->
              [
                error ~sm_name:scope ci.instance.loc
                  (Fmt.str
                     "duplicate instance '%s' in topology (first at %s:%d:%d)"
                     name prev_loc.Ast.file prev_loc.line prev_loc.col);
              ]
          | None ->
              Hashtbl.replace seen name ci.instance.loc;
              [])
      | _ -> [])
    members

let string_of_pattern_kind = function
  | Ast.Command -> "command"
  | Event -> "event"
  | Health -> "health"
  | Param -> "param"
  | Telemetry -> "telemetry"
  | Text_event -> "text event"
  | Time -> "time"

let check_duplicate_patterns ~scope members =
  let seen = Hashtbl.create 8 in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Connection_graph (Pattern p) -> (
          let kind_str = string_of_pattern_kind p.pattern_kind in
          match Hashtbl.find_opt seen kind_str with
          | Some (prev_loc : Ast.loc) ->
              [
                error ~sm_name:scope p.pattern_source.loc
                  (Fmt.str "duplicate %s connection pattern (first at %s:%d:%d)"
                     kind_str prev_loc.Ast.file prev_loc.line prev_loc.col);
              ]
          | None ->
              Hashtbl.replace seen kind_str p.pattern_source.loc;
              [])
      | _ -> [])
    members

let check_duplicate_topo_imports ~scope members =
  let seen = Hashtbl.create 8 in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Top_import qi -> (
          let name = Ast.string_of_qual_ident qi.data in
          match Hashtbl.find_opt seen name with
          | Some (prev_loc : Ast.loc) ->
              [
                error ~sm_name:scope qi.loc
                  (Fmt.str
                     "duplicate import of topology '%s' (first at %s:%d:%d)"
                     name prev_loc.Ast.file prev_loc.line prev_loc.col);
              ]
          | None ->
              Hashtbl.replace seen name qi.loc;
              [])
      | _ -> [])
    members

(* ── Connection pattern port validation ────────────────────────────── *)

let resolve_instance_comp tu_env name =
  match SMap.find_opt name tu_env.instances with
  | Some i -> component tu_env i.component
  | None -> None

(** [count_ports_of_type ?dir comp t] is the number of general ports of [comp]
    of type [t], in direction [dir] if given. *)
let count_ports_of_type ?dir (comp : Ast.def_component) port_type_name =
  let dir_ok (g : Ast.port_instance_general) =
    match (dir, g.kind) with
    | None, _ -> true
    | Some `Out, Output | Some `In, (Sync_input | Async_input | Guarded_input)
      ->
        true
    | Some _, _ -> false
  in
  List.fold_left
    (fun n ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_instance (General ({ port = Some qi; _ } as g))
        when dir_ok g && Ast.string_of_qual_ident qi.data = port_type_name ->
          n + 1
      | _ -> n)
    0 comp.members

let has_special_port_kind (comp : Ast.def_component) kind =
  List.exists
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_instance (Special s) -> s.kind = kind
      | _ -> false)
    comp.members

(* As fpp-check, a pattern source port is found by type and direction: an
   input, except the output of commands. *)
let check_source_port ?(dir = `In) ~scope loc comp port_type_name pattern_name =
  let n = count_ports_of_type ~dir comp port_type_name in
  let d = match dir with `In -> "input" | `Out -> "output" in
  if n = 0 then
    [
      errorf ~sm_name:scope loc "%s pattern source has no %s %s port"
        pattern_name port_type_name d;
    ]
  else if n > 1 then
    [
      errorf ~sm_name:scope loc
        "%s pattern source has multiple %s %s ports (expected one)" pattern_name
        port_type_name d;
    ]
  else []

let string_of_special_kind = function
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

let check_target_special ~scope loc comp kind pattern_name =
  if not (has_special_port_kind comp kind) then
    [
      errorf ~sm_name:scope loc "%s pattern target has no %s port" pattern_name
        (string_of_special_kind kind);
    ]
  else []

let check_pattern_source ~scope (p : Ast.graph_pattern_kind)
    (source : Ast.qual_ident Ast.node) comp =
  match p with
  | Command ->
      check_source_port ~scope source.loc comp "Fw.CmdReg" "command"
      @ check_source_port ~dir:`Out ~scope source.loc comp "Fw.Cmd" "command"
      @ check_source_port ~scope source.loc comp "Fw.CmdResponse" "command"
  | Event -> check_source_port ~scope source.loc comp "Fw.Log" "event"
  | Health ->
      let n_in = count_ports_of_type ~dir:`In comp "Svc.Ping" in
      if n_in = 0 then
        [
          errorf ~sm_name:scope source.loc
            "health pattern source has no Svc.Ping input port";
        ]
      else if n_in > 1 then
        [
          errorf ~sm_name:scope source.loc
            "health pattern source has multiple Svc.Ping input ports";
        ]
      else []
  | Param ->
      check_source_port ~scope source.loc comp "Fw.PrmGet" "param"
      @ check_source_port ~scope source.loc comp "Fw.PrmSet" "param"
  | Telemetry -> check_source_port ~scope source.loc comp "Fw.Tlm" "telemetry"
  | Text_event ->
      check_source_port ~scope source.loc comp "Fw.LogText" "text event"
  | Time -> check_source_port ~scope source.loc comp "Fw.Time" "time"

let check_pattern_target ~scope tu_env (p : Ast.graph_pattern_kind)
    (qi : Ast.qual_ident Ast.node) =
  let tname = Ast.string_of_qual_ident qi.data in
  match resolve_instance_comp tu_env tname with
  | None -> []
  | Some tcomp -> (
      match p with
      | Command ->
          check_target_special ~scope qi.loc tcomp Ast.Command_recv "command"
          @ check_target_special ~scope qi.loc tcomp Ast.Command_reg "command"
          @ check_target_special ~scope qi.loc tcomp Ast.Command_resp "command"
      | Event -> check_target_special ~scope qi.loc tcomp Ast.Event "event"
      | Health ->
          let n = count_ports_of_type tcomp "Svc.Ping" in
          if n < 2 then
            [
              errorf ~sm_name:scope qi.loc
                "health pattern target needs ping input and output ports";
            ]
          else []
      | Param ->
          check_target_special ~scope qi.loc tcomp Ast.Param_get "param"
          @ check_target_special ~scope qi.loc tcomp Ast.Param_set "param"
      | Telemetry ->
          check_target_special ~scope qi.loc tcomp Ast.Telemetry "telemetry"
      | Text_event ->
          check_target_special ~scope qi.loc tcomp Ast.Text_event "text event"
      | Time -> check_target_special ~scope qi.loc tcomp Ast.Time_get "time")

let check_pattern_ports ~scope tu_env (p : Ast.graph_pattern_kind)
    (source : Ast.qual_ident Ast.node) targets =
  let src_name = Ast.string_of_qual_ident source.data in
  match resolve_instance_comp tu_env src_name with
  | None -> []
  | Some comp ->
      check_pattern_source ~scope p source comp
      @ List.concat_map (check_pattern_target ~scope tu_env p) targets

let check_connection_patterns ~scope tu_env members =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Connection_graph (Pattern p) ->
          check_pattern_ports ~scope tu_env p.pattern_kind p.pattern_source
            p.pattern_targets
      | _ -> [])
    members

(* ── Direct connection validation ─────────────────────────────────── *)

let component_port (comp : Ast.def_component) port_name =
  List.find_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_instance (General g) when g.name.data = port_name ->
          Some g
      | Ast.Spec_port_instance (Special s) when s.name.data = port_name ->
          Some (general_of_special s)
      | _ -> None)
    comp.members

let is_internal_port (comp : Ast.def_component) port_name =
  List.exists
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_internal_port ip -> ip.name.data = port_name
      | _ -> false)
    comp.members

let is_output_port (g : Ast.port_instance_general) = g.kind = Output

let is_input_port (g : Ast.port_instance_general) =
  match g.kind with
  | Sync_input | Async_input | Guarded_input -> true
  | Output -> false

let port_has_return tu_env (qi : Ast.qual_ident) =
  match find tu_env (fun env -> env.port_defs) qi with
  | Some (_, def) -> Option.is_some def.return
  | None -> false

let is_matched_port (comp : Ast.def_component) port_name =
  List.exists
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_matching pm ->
          pm.port1.data = port_name || pm.port2.data = port_name
      | _ -> false)
    comp.members

let check_connection_types ~scope tu_env loc
    (from_port : Ast.port_instance_general)
    (to_port : Ast.port_instance_general) from_inst to_inst from_port_name
    to_port_name =
  let is_serial qi = Ast.string_of_qual_ident qi = "serial" in
  match (from_port.Ast.port, to_port.Ast.port) with
  | Some ft, Some tt ->
      let f_serial = is_serial ft.data in
      let t_serial = is_serial tt.data in
      if f_serial && t_serial then []
      else if f_serial then
        if port_has_return tu_env tt.data then
          [
            errorf ~sm_name:scope loc
              "serial port '%s.%s' cannot connect to typed port '%s.%s' with \
               return type"
              from_inst from_port_name to_inst to_port_name;
          ]
        else []
      else if t_serial then
        if port_has_return tu_env ft.data then
          [
            errorf ~sm_name:scope loc
              "typed port '%s.%s' with return type cannot connect to serial \
               port '%s.%s'"
              from_inst from_port_name to_inst to_port_name;
          ]
        else []
      else
        let ftn = Ast.string_of_qual_ident ft.data in
        let ttn = Ast.string_of_qual_ident tt.data in
        if ftn <> ttn then
          [
            errorf ~sm_name:scope loc
              "port type mismatch: '%s.%s' has type %s but '%s.%s' has type %s"
              from_inst from_port_name ftn to_inst to_port_name ttn;
          ]
        else []
  | Some ft, None ->
      if port_has_return tu_env ft.data then
        [
          errorf ~sm_name:scope loc
            "typed port '%s.%s' with return type cannot connect to serial port \
             '%s.%s'"
            from_inst from_port_name to_inst to_port_name;
        ]
      else []
  | None, Some tt ->
      if port_has_return tu_env tt.data then
        [
          errorf ~sm_name:scope loc
            "serial port '%s.%s' cannot connect to typed port '%s.%s' with \
             return type"
            from_inst from_port_name to_inst to_port_name;
        ]
      else []
  | None, None -> []

let check_internal_ports ~scope conn from_comp to_comp from_inst to_inst
    from_port_name to_port_name =
  (if is_internal_port from_comp from_port_name then
     [
       errorf ~sm_name:scope conn.Ast.from_port.loc
         "internal port '%s.%s' cannot appear in a topology connection"
         from_inst from_port_name;
     ]
   else [])
  @
  if is_internal_port to_comp to_port_name then
    [
      errorf ~sm_name:scope conn.to_port.loc
        "internal port '%s.%s' cannot appear in a topology connection" to_inst
        to_port_name;
    ]
  else []

let check_ports_exist ~scope conn from_comp to_comp from_inst to_inst
    from_port_name to_port_name =
  let from_port_opt = component_port from_comp from_port_name in
  let to_port_opt = component_port to_comp to_port_name in
  let diags =
    (match from_port_opt with
      | None ->
          [
            errorf ~sm_name:scope conn.Ast.from_port.loc
              "component instance '%s' has no port '%s'" from_inst
              from_port_name;
          ]
      | Some _ -> [])
    @
    match to_port_opt with
    | None ->
        [
          errorf ~sm_name:scope conn.Ast.to_port.loc
            "component instance '%s' has no port '%s'" to_inst to_port_name;
        ]
    | Some _ -> []
  in
  (from_port_opt, to_port_opt, diags)

let check_port_directions ~scope conn from_port to_port from_inst to_inst
    from_port_name to_port_name =
  (if is_input_port from_port then
     [
       errorf ~sm_name:scope conn.Ast.from_port.loc
         "connection source '%s.%s' has wrong direction: expected output port"
         from_inst from_port_name;
     ]
   else [])
  @
  if is_output_port to_port then
    [
      errorf ~sm_name:scope conn.Ast.to_port.loc
        "connection target '%s.%s' has wrong direction: expected input port"
        to_inst to_port_name;
    ]
  else []

(* An unmatched connection goes from or to a matched port. *)
let check_unmatched ~scope conn from_comp to_comp from_inst from_port_name
    to_port_name =
  if
    conn.Ast.unmatched
    && (not (is_matched_port from_comp from_port_name))
    && not (is_matched_port to_comp to_port_name)
  then
    [
      errorf ~sm_name:scope conn.from_port.loc
        "'unmatched' used on port '%s.%s' which is not in a port matching, nor \
         is the port it connects to"
        from_inst from_port_name;
    ]
  else []

let check_direct_connection ~scope tu_env (conn : Ast.connection) =
  let from_pid = conn.from_port.data in
  let to_pid = conn.to_port.data in
  let from_inst = Ast.string_of_qual_ident from_pid.component.data in
  let to_inst = Ast.string_of_qual_ident to_pid.component.data in
  let from_port_name = from_pid.port.data in
  let to_port_name = to_pid.port.data in
  match
    ( resolve_instance_comp tu_env from_inst,
      resolve_instance_comp tu_env to_inst )
  with
  | Some from_comp, Some to_comp ->
      let internal_diags =
        check_internal_ports ~scope conn from_comp to_comp from_inst to_inst
          from_port_name to_port_name
      in
      if internal_diags <> [] then internal_diags
      else
        let from_port_opt, to_port_opt, undefined_diags =
          check_ports_exist ~scope conn from_comp to_comp from_inst to_inst
            from_port_name to_port_name
        in
        if undefined_diags <> [] then undefined_diags
        else
          let from_port = Option.get from_port_opt in
          let to_port = Option.get to_port_opt in
          let direction_diags =
            check_port_directions ~scope conn from_port to_port from_inst
              to_inst from_port_name to_port_name
          in
          let type_diags =
            check_connection_types ~scope tu_env conn.from_port.loc from_port
              to_port from_inst to_inst from_port_name to_port_name
          in
          let unmatched_diag =
            check_unmatched ~scope conn from_comp to_comp from_inst
              from_port_name to_port_name
          in
          direction_diags @ type_diags @ unmatched_diag
  | _ -> []

let check_port_index ~scope tu_env (idx : Ast.expr Ast.node) ~inst ~port_name
    ~size_opt label =
  let v, diags = eval_expr ~scope tu_env idx in
  let neg =
    match v with
    | Int n when n < 0 ->
        [
          errorf ~sm_name:scope idx.loc "negative port number %d in %s" n label;
        ]
    | _ -> []
  in
  let bounds =
    match (v, size_opt) with
    | Int n, Some sz when n >= sz ->
        [
          errorf ~sm_name:scope idx.loc
            "port index %d on '%s.%s' exceeds port size %d" n inst port_name sz;
        ]
    | _ -> []
  in
  diags @ neg @ bounds

let port_size tu_env (comp : Ast.def_component) port_name =
  match component_port comp port_name with
  | Some g -> (
      match g.size with
      | Some sz -> (
          let v, _ = eval_expr ~scope:"" tu_env sz in
          match v with Int n -> Some n | _ -> None)
      | None -> Some 1)
  | None -> None

let check_duplicate_outputs ~scope tu_env connections =
  let seen = Hashtbl.create 16 in
  List.concat_map
    (fun conn_ann ->
      let conn : Ast.connection = (Ast.unannotate conn_ann).Ast.data in
      match conn.from_index with
      | Some ie -> (
          let from_pid = conn.from_port.data in
          let inst = Ast.string_of_qual_ident from_pid.component.data in
          let port = from_pid.port.data in
          let v, _ = eval_expr ~scope tu_env ie in
          match v with
          | Int n -> (
              let key = Fmt.str "%s.%s[%d]" inst port n in
              match Hashtbl.find_opt seen key with
              | Some (prev_loc : Ast.loc) ->
                  Hashtbl.replace seen key conn.from_port.loc;
                  [
                    errorf ~sm_name:scope conn.from_port.loc
                      "duplicate output connection on %s.%s[%d] (first at \
                       %s:%d:%d)"
                      inst port n prev_loc.Ast.file prev_loc.line prev_loc.col;
                  ]
              | None ->
                  Hashtbl.replace seen key conn.from_port.loc;
                  [])
          | _ -> [])
      | None -> [])
    connections

(* The location of the specifier of port [port_name] of [comp]. *)
let port_spec_loc (comp : Ast.def_component) port_name =
  List.find_map
    (fun ann ->
      let n = Ast.unannotate ann in
      match n.Ast.data with
      | Ast.Spec_port_instance (General g) when g.name.data = port_name ->
          Some n.loc
      | Ast.Spec_port_instance (Special s) when s.name.data = port_name ->
          Some n.loc
      | _ -> None)
    comp.members

(* Spec: the number of connections at an output port is in bounds for its
   size. The error is at the port specifier. *)
let check_output_counts ~scope tu_env connections =
  let counts = Hashtbl.create 16 in
  List.iter
    (fun conn_ann ->
      let conn : Ast.connection = (Ast.unannotate conn_ann).Ast.data in
      let from_pid = conn.from_port.data in
      let inst = Ast.string_of_qual_ident from_pid.component.data in
      let port = from_pid.port.data in
      let key = (inst, port) in
      let prev = Option.value ~default:0 (Hashtbl.find_opt counts key) in
      Hashtbl.replace counts key (prev + 1))
    connections;
  Hashtbl.fold
    (fun (inst, port) count acc ->
      match resolve_instance_comp tu_env inst with
      | Some comp -> (
          match (port_size tu_env comp port, port_spec_loc comp port) with
          | Some sz, Some loc when count > sz ->
              errorf ~sm_name:scope loc
                "too many connections on output port %s.%s (%d connections, \
                 port size %d)"
                inst port count sz
              :: acc
          | _ -> acc)
      | None -> acc)
    counts []

let all_connections members =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Connection_graph (Direct d) -> d.graph_connections
      | _ -> [])
    members

let check_output_numbers ~scope tu_env members =
  let connections = all_connections members in
  check_duplicate_outputs ~scope tu_env connections
  @ check_output_counts ~scope tu_env connections

let check_direct_connections ~scope tu_env members =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Connection_graph (Direct d) ->
          let per_conn_diags =
            List.concat_map
              (fun conn_ann ->
                let conn : Ast.connection =
                  (Ast.unannotate conn_ann).Ast.data
                in
                let type_diags = check_direct_connection ~scope tu_env conn in
                let from_pid = conn.from_port.data in
                let to_pid = conn.to_port.data in
                let from_inst =
                  Ast.string_of_qual_ident from_pid.component.data
                in
                let to_inst = Ast.string_of_qual_ident to_pid.component.data in
                let from_size =
                  match resolve_instance_comp tu_env from_inst with
                  | Some comp -> port_size tu_env comp from_pid.port.data
                  | None -> None
                in
                let to_size =
                  match resolve_instance_comp tu_env to_inst with
                  | Some comp -> port_size tu_env comp to_pid.port.data
                  | None -> None
                in
                let idx_diags =
                  (match conn.from_index with
                    | Some idx ->
                        check_port_index ~scope tu_env idx ~inst:from_inst
                          ~port_name:from_pid.port.data ~size_opt:from_size
                          "source"
                    | None -> [])
                  @
                  match conn.to_index with
                  | Some idx ->
                      check_port_index ~scope tu_env idx ~inst:to_inst
                        ~port_name:to_pid.port.data ~size_opt:to_size "target"
                  | None -> []
                in
                type_diags @ idx_diags)
              d.graph_connections
          in
          per_conn_diags
      | _ -> [])
    members

(* ── Topology instance collection ─────────────────────────────────── *)

let collect_topo_instances members =
  let tbl = Hashtbl.create 8 in
  List.iter
    (fun (name, (ci : Ast.spec_comp_instance)) ->
      Hashtbl.replace tbl name ci.instance.loc)
    (Topology.instance_names members);
  tbl

(* The instance [qi] is one of [topo_instances]. *)
let check_in_topology ~scope topo_instances (qi : Ast.qual_ident Ast.node) =
  let name = Ast.string_of_qual_ident qi.data in
  if not (Hashtbl.mem topo_instances name) then
    [ errorf ~sm_name:scope qi.loc "instance '%s' not in topology" name ]
  else []

(* The instances that the connections and the ports of [members] name are in
   the topology. *)
let check_connection_instance_refs ~scope topo_instances members =
  let check = check_in_topology ~scope topo_instances in
  List.concat_map
    (fun ann ->
      match ((Ast.unannotate ann).Ast.data : Ast.topology_member) with
      | Port p -> check p.port.data.component
      | Ast.Connection_graph (Pattern p) ->
          check p.pattern_source @ List.concat_map check p.pattern_targets
      | Ast.Connection_graph (Direct d) ->
          List.concat_map
            (fun ann ->
              let conn : Ast.connection = (Ast.unannotate ann).Ast.data in
              check conn.from_port.data.component
              @ check conn.to_port.data.component)
            d.graph_connections
      | _ -> [])
    members

(* Spec: a topology port names a port instance, which an internal port is
   not. *)
let check_topology_port_kinds ~scope tu_env members =
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      match (n.Ast.data : Ast.topology_member) with
      | Port p -> (
          let pid = p.port.data in
          let inst = Ast.string_of_qual_ident pid.component.data in
          match resolve_instance_comp tu_env inst with
          | Some comp when is_internal_port comp pid.port.data ->
              [
                errorf ~sm_name:scope n.loc
                  "topology port '%s' cannot point to internal port '%s.%s'"
                  p.name.data inst pid.port.data;
              ]
          | _ -> [])
      | _ -> [])
    members

(* ── Telemetry packet validation ──────────────────────────────────── *)

let check_duplicate_packet_set_names ~scope members =
  let seen = Hashtbl.create 4 in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Tlm_packet_set ps -> (
          let name = ps.name.data in
          match Hashtbl.find_opt seen name with
          | Some (prev_loc : Ast.loc) ->
              [
                errorf ~sm_name:scope ps.name.loc
                  "duplicate telemetry packet set '%s' (first at %s:%d:%d)" name
                  prev_loc.Ast.file prev_loc.line prev_loc.col;
              ]
          | None ->
              Hashtbl.replace seen name ps.name.loc;
              [])
      | _ -> [])
    members

let split_channel_ref (qi : Ast.qual_ident Ast.node) =
  match qi.data with
  | Ast.Qualified (q, name) ->
      Some (Ast.string_of_qual_ident q.data, name.data, q.loc)
  | Ast.Unqualified _ | Ast.Absolute _ -> None

let component_has_tlm_channel (comp : Ast.def_component) channel_name =
  List.exists
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_tlm_channel c -> c.name.data = channel_name
      | _ -> false)
    comp.members

let collect_component_tlm_channels (comp : Ast.def_component) =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_tlm_channel c -> Some c.name.data
      | _ -> None)
    comp.members

let check_channel_ref ~scope tu_env topo_instances
    (qi : Ast.qual_ident Ast.node) =
  match split_channel_ref qi with
  | None -> []
  | Some (inst_name, channel_name, inst_loc) ->
      let in_topo =
        if not (Hashtbl.mem topo_instances inst_name) then
          [
            errorf ~sm_name:scope inst_loc "instance '%s' not in topology"
              inst_name;
          ]
        else []
      in
      let channel_ok =
        match resolve_instance_comp tu_env inst_name with
        | None -> []
        | Some comp ->
            if not (component_has_tlm_channel comp channel_name) then
              [
                errorf ~sm_name:scope qi.loc
                  "instance '%s' has no telemetry channel '%s'" inst_name
                  channel_name;
              ]
            else []
      in
      in_topo @ channel_ok

let check_packet_dup_names ~scope members =
  let seen = Hashtbl.create 8 in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Packet pkt -> (
          let name = pkt.name.data in
          match Hashtbl.find_opt seen name with
          | Some (prev_loc : Ast.loc) ->
              [
                errorf ~sm_name:scope pkt.name.loc
                  "duplicate packet name '%s' (first at %s:%d:%d)" name
                  prev_loc.Ast.file prev_loc.line prev_loc.col;
              ]
          | None ->
              Hashtbl.replace seen name pkt.name.loc;
              [])
      | _ -> [])
    members

let check_packet_ids ~scope tu_env members =
  let seen_ids = Hashtbl.create 8 in
  let next_implicit = ref 0 in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Packet pkt -> (
          match pkt.id with
          | Some id_expr ->
              let nonneg = check_nonneg_id ~scope tu_env id_expr "packet ID" in
              let v, _ = eval_expr ~scope tu_env id_expr in
              let dup =
                match v with
                | Int n -> (
                    next_implicit := n + 1;
                    match Hashtbl.find_opt seen_ids n with
                    | Some (prev_loc : Ast.loc) ->
                        [
                          errorf ~sm_name:scope id_expr.loc
                            "duplicate packet ID %d (first at %s:%d:%d)" n
                            prev_loc.Ast.file prev_loc.line prev_loc.col;
                        ]
                    | None ->
                        Hashtbl.replace seen_ids n id_expr.loc;
                        [])
                | _ -> []
              in
              nonneg @ dup
          | None -> (
              let implicit_id = !next_implicit in
              let loc = pkt.name.loc in
              next_implicit := implicit_id + 1;
              match Hashtbl.find_opt seen_ids implicit_id with
              | Some (prev_loc : Ast.loc) ->
                  Hashtbl.replace seen_ids implicit_id loc;
                  [
                    errorf ~sm_name:scope loc
                      "duplicate packet ID %d (implicit, first at %s:%d:%d)"
                      implicit_id prev_loc.Ast.file prev_loc.line prev_loc.col;
                  ]
              | None ->
                  Hashtbl.replace seen_ids implicit_id loc;
                  []))
      | _ -> [])
    members

let check_packet_groups ~scope tu_env members =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Packet pkt ->
          let g = pkt.group in
          let nonneg = check_nonneg_id ~scope tu_env g "packet group level" in
          let v, _ = eval_expr ~scope tu_env g in
          let range =
            match v with
            | Int n when n > 0xFFFF_FFFF ->
                [
                  errorf ~sm_name:scope g.loc
                    "packet group level %d out of range" n;
                ]
            | _ -> []
          in
          nonneg @ range
      | _ -> [])
    members

let check_packet_channels ~scope tu_env topo_instances members =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Packet pkt ->
          List.concat_map
            (check_channel_ref ~scope tu_env topo_instances)
            pkt.channels
      | _ -> [])
    members

let collect_used_channels members =
  let used = Hashtbl.create 16 in
  List.iter
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Packet pkt ->
          List.iter
            (fun qi ->
              let key = Ast.string_of_qual_ident qi.Ast.data in
              Hashtbl.replace used key qi.loc)
            pkt.channels
      | _ -> ())
    members;
  used

let check_used_and_omitted ~scope members omit =
  let used = collect_used_channels members in
  List.concat_map
    (fun qi ->
      let key = Ast.string_of_qual_ident qi.Ast.data in
      match Hashtbl.find_opt used key with
      | Some _ ->
          [
            errorf ~sm_name:scope qi.loc "channel '%s' is both used and omitted"
              key;
          ]
      | None -> [])
    omit

let check_channel_coverage ~scope tu_env topo_instances members omit =
  let used = Hashtbl.create 16 in
  List.iter
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Packet pkt ->
          List.iter
            (fun qi ->
              Hashtbl.replace used (Ast.string_of_qual_ident qi.Ast.data) ())
            pkt.channels
      | _ -> ())
    members;
  let omitted = Hashtbl.create 16 in
  List.iter
    (fun qi ->
      Hashtbl.replace omitted (Ast.string_of_qual_ident qi.Ast.data) ())
    omit;
  Hashtbl.fold
    (fun inst_name inst_loc acc ->
      match resolve_instance_comp tu_env inst_name with
      | None -> acc
      | Some comp ->
          let channels = collect_component_tlm_channels comp in
          List.fold_left
            (fun acc ch ->
              let key = inst_name ^ "." ^ ch in
              if (not (Hashtbl.mem used key)) && not (Hashtbl.mem omitted key)
              then
                errorf ~sm_name:scope inst_loc
                  "channel '%s' is neither used nor omitted" key
                :: acc
              else acc)
            acc channels)
    topo_instances []

let check_tlm_packet_set ~scope tu_env topo_instances
    (ps : Ast.spec_tlm_packet_set) =
  check_packet_dup_names ~scope ps.members
  @ check_packet_ids ~scope tu_env ps.members
  @ check_packet_groups ~scope tu_env ps.members
  @ check_packet_channels ~scope tu_env topo_instances ps.members
  @ List.concat_map (check_channel_ref ~scope tu_env topo_instances) ps.omit
  @ check_used_and_omitted ~scope ps.members ps.omit
  @ check_channel_coverage ~scope tu_env topo_instances ps.members ps.omit

(* As fpp-check: the packets are those of the dictionary of a deployment. *)
let check_tlm_packet_sets ~scope ~deployment tu_env topo_instances members =
  check_duplicate_packet_set_names ~scope members
  @ List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Tlm_packet_set ps when not deployment ->
            [
              error ~sm_name:scope ps.name.loc
                "only a deployment topology may specify a telemetry packet set";
            ]
        | Ast.Tlm_packet_set ps ->
            check_tlm_packet_set ~scope tu_env topo_instances ps
        | _ -> [])
      members
(* ── Unconnected port detection ─────────────────────────────────────── *)

(** The input ports that something connects to: by a connection, direct or made
    by a pattern, or by naming them as ports of the topology. *)
let collect_connected_input_ports tu_env members =
  let connected = Hashtbl.create 32 in
  List.iter
    (fun (c : Topology.connection) ->
      Hashtbl.replace connected (c.to_.instance ^ "." ^ c.to_.port) true)
    (Topology.connections tu_env members);
  List.iter
    (fun (ann : Ast.topology_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Port { port = p; _ } ->
          let inst = Ast.string_of_qual_ident p.data.component.data in
          Hashtbl.replace connected (inst ^ "." ^ p.data.port.data) true
      | _ -> ())
    members;
  connected

let collect_source_instances members =
  let sources = Hashtbl.create 16 in
  let collect members =
    List.iter
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Connection_graph (Direct d) ->
            List.iter
              (fun conn_ann ->
                let conn : Ast.connection =
                  (Ast.unannotate conn_ann).Ast.data
                in
                let from_inst =
                  Ast.string_of_qual_ident conn.from_port.data.component.data
                in
                Hashtbl.replace sources from_inst true)
              d.graph_connections
        | _ -> ())
      members
  in
  collect members;
  sources

let check_unconnected_ports ~scope tu_env topo_instances members =
  let connected = collect_connected_input_ports tu_env members in
  let sources = collect_source_instances members in
  Hashtbl.fold
    (fun inst_name inst_loc acc ->
      match resolve_instance_comp tu_env inst_name with
      | None -> acc
      | Some comp ->
          (* Check whether this instance has any connected input port *)
          let is_ever_target =
            List.exists
              (fun ann ->
                match (Ast.unannotate ann).Ast.data with
                | Ast.Spec_port_instance (General g)
                  when g.kind = Sync_input || g.kind = Async_input
                       || g.kind = Guarded_input ->
                    Hashtbl.mem connected (inst_name ^ "." ^ g.name.data)
                | _ -> false)
              comp.members
          in
          (* Skip instances that are only sources, never targets:
             they participate via the connection group method name
             (e.g. start, connect_device) rather than the connect port. *)
          if (not is_ever_target) && Hashtbl.mem sources inst_name then acc
          else
            List.fold_left
              (fun acc ann ->
                match (Ast.unannotate ann).Ast.data with
                | Ast.Spec_port_instance (General g)
                  when g.kind = Sync_input || g.kind = Async_input
                       || g.kind = Guarded_input ->
                    let key = inst_name ^ "." ^ g.name.data in
                    if not (Hashtbl.mem connected key) then
                      warningf ~sm_name:scope inst_loc
                        "input port '%s.%s' has no incoming connection"
                        inst_name g.name.data
                      :: acc
                    else acc
                | _ -> acc)
              acc comp.members)
    topo_instances []

(* ── Synchronous cycle detection ──────────────────────────────────── *)

let build_sync_graph tu_env members =
  let adj = Hashtbl.create 16 in
  let add_edge from_inst to_inst =
    let prev = Option.value ~default:[] (Hashtbl.find_opt adj from_inst) in
    if not (List.mem to_inst prev) then
      Hashtbl.replace adj from_inst (to_inst :: prev)
  in
  List.iter
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Connection_graph (Direct d) ->
          List.iter
            (fun conn_ann ->
              let conn : Ast.connection = (Ast.unannotate conn_ann).Ast.data in
              let from_pid = conn.from_port.data in
              let to_pid = conn.to_port.data in
              let from_inst =
                Ast.string_of_qual_ident from_pid.component.data
              in
              let to_inst = Ast.string_of_qual_ident to_pid.component.data in
              let to_port_name = to_pid.port.data in
              match resolve_instance_comp tu_env to_inst with
              | Some comp -> (
                  match component_port comp to_port_name with
                  | Some g when g.kind = Sync_input ->
                      add_edge from_inst to_inst
                  | _ -> ())
              | None -> ())
            d.graph_connections
      | _ -> ())
    members;
  adj

let detect_cycles adj topo_instances =
  let white = 0 and grey = 1 and black = 2 in
  let colour = Hashtbl.create 16 in
  let cycles = ref [] in
  let path = ref [] in
  let rec dfs node =
    Hashtbl.replace colour node grey;
    path := node :: !path;
    let neighbours = Option.value ~default:[] (Hashtbl.find_opt adj node) in
    List.iter
      (fun next ->
        match Option.value ~default:white (Hashtbl.find_opt colour next) with
        | c when c = grey ->
            let cycle =
              let rec take = function
                | [] -> []
                | x :: rest -> if x = next then [ x ] else x :: take rest
              in
              take !path
            in
            cycles := List.rev cycle :: !cycles
        | c when c = white -> dfs next
        | _ -> ())
      neighbours;
    path := List.tl !path;
    Hashtbl.replace colour node black
  in
  Hashtbl.iter
    (fun inst _ ->
      if Option.value ~default:white (Hashtbl.find_opt colour inst) = white then
        dfs inst)
    topo_instances;
  !cycles

let check_sync_cycles ~scope tu_env topo_instances members =
  let adj = build_sync_graph tu_env members in
  let cycles = detect_cycles adj topo_instances in
  List.map
    (fun cycle ->
      let cycle_str = String.concat " -> " cycle ^ " -> " ^ List.hd cycle in
      let loc =
        match Hashtbl.find_opt topo_instances (List.hd cycle) with
        | Some l -> l
        | None -> Ast.dummy_loc
      in
      warning ~sm_name:scope loc ("synchronous port cycle: " ^ cycle_str))
    cycles

(* ── Implemented interfaces ─────────────────────────────────────────── *)

(* What an interface fixes of a port instance: its kind, type and size. *)
type signature =
  | General_port of Ast.general_port_kind * string option * int option
  | Special_port of Ast.special_port_kind * Ast.special_input_kind option

let signature tu_env : Ast.spec_port_instance -> signature = function
  | General g ->
      let size =
        match g.size with
        | None -> Some 1
        | Some e -> (
            match eval_expr ~scope:"" tu_env e with
            | Int n, _ -> Some n
            | _ -> None)
      in
      let port_type (q : Ast.qual_ident Ast.node) =
        Ast.string_of_qual_ident q.data
      in
      General_port (g.kind, Option.map port_type g.port, size)
  | Special s -> Special_port (s.kind, s.input_kind)

let port_instance_name : Ast.spec_port_instance -> string = function
  | General g -> g.name.data
  | Special s -> s.name.data

let port_instance (comp : Ast.def_component) name =
  List.find_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_instance p when port_instance_name p = name -> Some p
      | _ -> None)
    comp.members

let topology_ports (x : Topology.t) =
  List.filter_map
    (fun (_, (m : Ast.topology_member Ast.node), _) ->
      match m.data with
      | Ast.Port p ->
          let pid = p.port.data in
          let instance = Ast.string_of_qual_ident pid.component.data in
          Option.bind (resolve_instance_comp x.env instance) (fun comp ->
              Option.map
                (fun i -> (p.name.data, signature x.env i))
                (port_instance comp pid.port.data))
      | _ -> None)
    x.own

(* The ports of the component instance or topology [qi], by name, with their
   signature. *)
let instance_ports ctx tu_env (qi : Ast.qual_ident Ast.node) =
  match symbol ~want:[ Instance; Topology ] tu_env qi.data with
  | Some { kind = Instance; full_name; _ } ->
      Option.map
        (fun (_, (comp : Ast.def_component)) ->
          List.filter_map
            (fun ann ->
              match (Ast.unannotate ann).Ast.data with
              | Ast.Spec_port_instance p ->
                  Some (port_instance_name p, signature tu_env p)
              | _ -> None)
            comp.members)
        (Topology.instance ctx full_name)
  | Some { kind = Topology; full_name; _ } ->
      Option.map
        (fun (env, t) -> topology_ports (Topology.expand ctx full_name env t))
        (find tu_env (fun env -> env.topologies) qi.data)
  | _ -> None

(* The ports of the interface [q] that [ports] lack or give another signature,
   with the problem and where the interface defines them. *)
let unimplemented tu_env q ports =
  List.filter_map
    (fun ((loc : Ast.loc), p) ->
      let name = port_instance_name p in
      let problem =
        match List.assoc_opt name ports with
        | None -> Some "is missing"
        | Some s when s <> signature tu_env p ->
            Some "does not match its definition in the interface"
        | Some _ -> None
      in
      Option.map (fun problem -> (name, problem, loc)) problem)
    (Topology.interface_ports tu_env q)

(* Each interface that the topology [x] implements is in scope at [tu_env], and
   each of its ports is a port of [x] with the same signature. *)
let check_implements ~scope tu_env (x : Topology.t) =
  let ports = topology_ports x in
  List.concat_map
    (fun (q : Ast.qual_ident Ast.node) ->
      match check_symbol_as_interface ~scope tu_env q with
      | [] ->
          List.map
            (fun (name, problem, (loc : Ast.loc)) ->
              errorf ~sm_name:scope q.loc
                "topology '%s' does not implement interface '%s': port '%s' %s \
                 (defined at %s:%d:%d)"
                x.full_name
                (Ast.string_of_qual_ident q.data)
                name problem loc.file loc.line loc.col)
            (unimplemented tu_env q ports)
      | diags -> diags)
    x.topo.implements

let check_instance_arg ctx tu_env ~scope ~name ~interface instance =
  match instance_ports ctx tu_env instance with
  | None -> []
  | Some ports ->
      List.map
        (fun (port, problem, _) ->
          errorf ~sm_name:scope instance.Ast.loc
            "'%s' does not implement interface '%s' of template parameter \
             '%s': port '%s' %s"
            (Ast.string_of_qual_ident instance.data)
            (Ast.string_of_qual_ident interface.Ast.data)
            name port problem)
        (unimplemented tu_env interface ports)

(* ── Topology orchestrator ─────────────────────────────────────────── *)

(** Run a check on all the members of a topology, without what it already says
    on one of the parts. *)
let whole_topology (x : Topology.t) check =
  let run (x : Topology.t) =
    check x.env (collect_topo_instances x.members) x.members
  in
  let known = List.concat_map run x.parts in
  List.filter
    (fun (d : diagnostic) ->
      not
        (List.exists
           (fun (k : diagnostic) -> k.loc = d.loc && k.msg = d.msg)
           known))
    (run x)

let check_topology ~scope ~unconnected ~sync_cycle ctx env
    (topo : Ast.def_topology) ~full_name =
  let x = Topology.expand ctx full_name env topo in
  let topo_instances = collect_topo_instances x.members in
  let whole = whole_topology x in
  let core =
    check_member_refs ~scope env topo.members
    @ check_implements ~scope env x
    @ check_duplicate_topo_instances ~scope topo.members
    @ check_duplicate_patterns ~scope x.own
    @ check_duplicate_topo_imports ~scope topo.members
    @ List.map (fun (loc, msg) -> error ~sm_name:scope loc msg) x.errors
    @ check_connection_instance_refs ~scope topo_instances x.own
    @ check_topology_port_kinds ~scope x.env x.own
    @ check_connection_patterns ~scope x.env x.own
    @ check_direct_connections ~scope x.env x.own
    @ whole (fun env _ -> check_output_numbers ~scope env)
    @ check_tlm_packet_sets ~scope ~deployment:topo.deployment x.env
        topo_instances x.own
    @ whole (fun env _ members ->
        List.map
          (fun (loc, msg) -> error ~sm_name:scope loc msg)
          (Topology.numbering_errors env members))
  in
  let unc =
    Check_env.run_analysis unconnected (fun () ->
        whole (check_unconnected_ports ~scope))
  in
  let sync =
    Check_env.run_analysis sync_cycle (fun () ->
        whole (check_sync_cycles ~scope))
  in
  core @ unc @ sync

(* ── Systems ───────────────────────────────────────────────────────── *)

(* A model has at most one system definition. *)
let check_one_system ~scope members =
  let rec systems members =
    List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_system (s : Ast.def_system) -> [ s.name ]
        | Ast.Def_module m -> systems m.members
        | _ -> [])
      members
  in
  match systems members with
  | [] -> []
  | (first : Ast.ident Ast.node) :: rest ->
      List.map
        (fun (s : Ast.ident Ast.node) ->
          errorf ~sm_name:scope s.loc
            "duplicate system definition '%s': a model has at most one (first \
             defined at %s:%d:%d)"
            s.data first.loc.file first.loc.line first.loc.col)
        rest

(* ── Entry point ───────────────────────────────────────────────────── *)

let run ~scope ~unconnected ~sync_cycle tu_env members =
  let ctx = Topology.ctx tu_env in
  let rec walk check ~scope ~path env members =
    List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_module m ->
            let name = m.name.data in
            walk check
              ~scope:(scope ^ "." ^ name)
              ~path:(path ^ name ^ ".")
              (enter_module env name) m.members
        | def -> check ~scope ~path env def)
      members
  in
  let instance ~scope ~path:_ env = function
    | Ast.Def_component_instance i -> check_component_instance ~scope env i
    | _ -> []
  in
  let topology ~scope ~path env = function
    | Ast.Def_topology t ->
        let name = t.name.data in
        check_topology
          ~scope:(scope ^ "." ^ name)
          ~unconnected ~sync_cycle ctx env t ~full_name:(path ^ name)
    | Ast.Def_system s -> (
        let qi = s.topology in
        match find env (fun env -> env.topologies) qi.data with
        | Some (_, t) when not t.deployment ->
            [
              errorf ~sm_name:scope qi.loc "'%s' is not a deployment topology"
                (Ast.string_of_qual_ident qi.data);
            ]
        | _ -> check_symbol_as_topology ~scope env qi)
    | _ -> []
  in
  walk instance ~scope ~path:"" tu_env members
  @ check_instance_id_conflicts ~scope tu_env members
  @ walk topology ~scope ~path:"" tu_env members
  @ check_one_system ~scope members
