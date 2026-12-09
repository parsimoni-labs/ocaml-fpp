open Check_env
open Check_tu_env

(* The location of the first member of [comp] that satisfies [p]. *)
let first p (comp : Ast.def_component) =
  List.find_map
    (fun ann ->
      let n = Ast.unannotate ann in
      if p n.Ast.data then Some n.loc else None)
    comp.members

let has p comp = Option.is_some (first p comp)

let has_data_products =
  has (function Ast.Spec_container _ | Ast.Spec_record _ -> true | _ -> false)

let check_async_port_type ~scope ~loc tu_env (qi : Ast.qual_ident Ast.node)
    port_name =
  let port_def =
    match symbol `Port tu_env qi.data with
    | Some { def = Port_def p; _ } -> Some p
    | _ -> None
  in
  match port_def with
  | Some p -> (
      match p.return with
      | Some _ ->
          [
            error ~scope loc
              (Fmt.str "async input port '%s' cannot have return type" port_name);
          ]
      | None -> [])
  | None -> []

(* The parameters of [params] that repeat a name, at the parameter. *)
let check_duplicate_params ~scope (params : Ast.formal_param_list) =
  duplicates ~scope ~previous:"parameter"
    (List.map
       (fun ann ->
         let fp : Ast.formal_param Ast.node = Ast.unannotate ann in
         let name = fp.data.name.data in
         (name, fp.loc, Fmt.str "duplicate parameter '%s'" name))
       params)

(* Commands, events and internal ports have no ref parameter: the error is at
   the specifier at [loc]. *)
let check_no_ref_params ~scope ~loc what (name : Ast.ident Ast.node)
    (params : Ast.formal_param_list) =
  if
    List.exists
      (fun ann ->
        let fp : Ast.formal_param = (Ast.unannotate ann).Ast.data in
        fp.kind = Ref)
      params
  then [ errorf ~scope loc "%s '%s' cannot have ref parameters" what name.data ]
  else []

(* The special ports that a kind of dictionary specifier needs, as the FPP spec
   tables them. *)
let required_ports =
  [
    ( has (function Ast.Spec_command _ -> true | _ -> false),
      "commands",
      [ Ast.Command_recv; Command_reg; Command_resp ] );
    ( has (function Ast.Spec_event _ -> true | _ -> false),
      "events",
      [ Event; Text_event; Time_get ] );
    ( has (function Ast.Spec_param _ -> true | _ -> false),
      "parameters",
      [ Command_recv; Command_reg; Command_resp; Param_get; Param_set ] );
    ( has (function Ast.Spec_tlm_channel _ -> true | _ -> false),
      "telemetry",
      [ Telemetry; Time_get ] );
    (has_data_products, "data products", [ Product_send; Time_get ]);
  ]

let check_required_ports ~scope ~loc (comp : Ast.def_component) =
  List.concat_map
    (fun (has, what, kinds) ->
      if not (has comp) then []
      else
        List.filter_map
          (fun kind ->
            if Option.is_some (Topology.special_port comp kind) then None
            else
              Some
                (error ~scope loc
                   (Fmt.str "component '%s' has %s but no %s port"
                      comp.name.data what
                      (Ast.string_of_special_port_kind kind))))
          kinds)
    required_ports

(* [comp_errors ~scope ~loc fmt] is the error [fmt] about the component at
   [loc]. *)
let comp_errors ~scope ~loc fmt =
  Fmt.kstr (fun msg -> [ error ~scope loc msg ]) fmt

(* As fpp-check: a component with containers or records gets the buffers of its
   products, synchronously (get) or not (request, answered on recv). *)
let check_product_ports ~scope ~loc (comp : Ast.def_component) =
  let err fmt = comp_errors ~scope ~loc fmt in
  let name = comp.name.data in
  let has_port kind = Option.is_some (Topology.special_port comp kind) in
  (if
     has_data_products comp
     && not (has_port Product_get || has_port Product_request)
   then
     err "component '%s' has data products but no product get or request port"
       name
   else [])
  @
  if has_port Product_request && not (has_port Product_recv) then
    err "component '%s' has a product request port but no product recv port"
      name
  else []

(* A component with containers has records, and the converse. The error is at
   the first specifier of the kind present. *)
let check_containers_and_records ~scope (comp : Ast.def_component) =
  let name = comp.name.data in
  let container =
    first (function Ast.Spec_container _ -> true | _ -> false) comp
  and record = first (function Ast.Spec_record _ -> true | _ -> false) comp in
  match (container, record) with
  | Some loc, None ->
      [ errorf ~scope loc "component '%s' has containers but no records" name ]
  | None, Some loc ->
      [ errorf ~scope loc "component '%s' has records but no containers" name ]
  | _ -> []

let check_product_port_reqs ~scope ~loc comp =
  check_product_ports ~scope ~loc comp
  @ check_containers_and_records ~scope comp

let string_of_async_kind : Topology.async_kind -> string = function
  | Port -> "async input port"
  | Command -> "async command"
  | Internal -> "internal port"
  | State_machine -> "state machine instance"

(* The async inputs of [comp], each at its specifier: those that
   {!Topology.async_inputs} finds in the member alone. *)
let async_inputs tu_env (comp : Ast.def_component) =
  List.concat_map
    (fun ann ->
      let (n : Ast.component_member Ast.node) = Ast.unannotate ann in
      List.map
        (fun i -> (n.loc, i))
        (Topology.async_inputs tu_env { comp with members = [ ann ] }))
    comp.members

(* As fpp-check, an active or queued component has an async input, and a
   passive one has none: [comp] has the ports of its imports, each at its
   specifier in the interface. *)
let check_async_inputs ~scope ~loc tu_env (comp : Ast.def_component) =
  match (comp.kind, async_inputs tu_env comp) with
  | (Active | Queued), [] ->
      [
        errorf ~scope loc "%s component '%s' must have at least one async input"
          (Ast.string_of_component_kind comp.kind)
          comp.name.data;
      ]
  | (Active | Queued), _ :: _ -> []
  | Passive, inputs ->
      List.map
        (fun (loc, (i : Topology.async_input)) ->
          errorf ~scope loc "passive component '%s' may not have %s '%s'"
            comp.name.data
            (string_of_async_kind i.kind)
            i.name)
        inputs

let check_port_requirements ~scope ~loc tu_env (comp : Ast.def_component) =
  check_async_inputs ~scope ~loc tu_env comp
  @ check_required_ports ~scope ~loc comp
  @ check_product_port_reqs ~scope ~loc comp

(* As fpp-check, only an async input has a priority or a queue full
   behaviour. *)
let check_async_only ~scope ~async (priority : Ast.expr Ast.node option)
    (queue_full : Ast.queue_full Ast.node option) =
  if async then []
  else
    (match priority with
      | Some e -> [ error ~scope e.loc "only async input may have a priority" ]
      | None -> [])
    @
    match queue_full with
    | Some qf ->
        [ error ~scope qf.loc "only async input may have queue full behavior" ]
    | None -> []

let check_command_spec ~scope ~loc tu_env (cmd : Ast.spec_command) =
  let diags = ref [] in
  let add_all ds = diags := List.rev_append ds !diags in
  (match cmd.opcode with
  | Some e -> add_all (check_nonneg_id ~scope tu_env e "command opcode")
  | None -> ());
  (match cmd.priority with
  | Some e -> add_all (check_numeric_expr ~scope tu_env e "command priority")
  | None -> ());
  add_all
    (check_async_only ~scope ~async:(cmd.kind = Async) cmd.priority
       cmd.queue_full);
  add_all (check_no_ref_params ~scope ~loc "command" cmd.name cmd.params);
  add_all (check_duplicate_params ~scope cmd.params);
  List.rev !diags

(* A throttle period converts to [{ seconds: U32, useconds: U32 }], and its
   microseconds are fewer than a million. *)
let check_throttle_period ~scope tu_env (e : Ast.expr Ast.node) =
  let period = "{ seconds: U32, useconds: U32 }" in
  let range name max = function
    | (Int n | Enum { value = n; _ }) when n < 0 || n > max ->
        [ errorf ~scope e.loc "%s %d is out of range [0, %d]" name n max ]
    | Int _ | Float _ | Enum _ | Unknown -> []
    | Bool _ | String _ | Array _ | Struct _ ->
        [ errorf ~scope e.loc "cannot convert %s to U32" name ]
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
            errorf ~scope e.loc "cannot convert a struct with member %s to %s" m
              period;
          ]
      | None ->
          List.concat_map (fun (m, v) -> range m (List.assoc m members) v) ms)
  | (Int _ | Float _ | Enum _) as v ->
      List.concat_map (fun (m, max) -> range m max v) members
  | Unknown -> []
  | Bool _ | String _ | Array _ ->
      [ errorf ~scope e.loc "cannot convert to %s" period ]

let check_event_spec ~scope ~loc tu_env (ev : Ast.spec_event) =
  let diags = ref [] in
  let add_all ds = diags := List.rev_append ds !diags in
  (match ev.id with
  | Some e -> add_all (check_nonneg_id ~scope tu_env e "event ID")
  | None -> ());
  add_all (check_no_ref_params ~scope ~loc "event" ev.name ev.params);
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
      match int_of_value v with
      | None -> ()
      | Some n -> (
          match check_int32 ~scope t.count "throttle count" n with
          | _ :: _ as range -> add_all range
          | [] when n < 0 ->
              add_all
                [
                  error ~scope t.count.loc "throttle count must be non-negative";
                ]
          | [] when n = 0 ->
              add_all [ error ~scope loc "throttle count must be positive" ]
          | [] -> ()))
  | None -> ());
  List.rev !diags

let check_general_port_type ~scope ~loc tu_env (g : Ast.port_instance_general) =
  match g.port with
  | Some qi ->
      check_symbol_as Port ~scope tu_env qi
      @
      if g.kind = Async_input then
        check_async_port_type ~scope ~loc tu_env qi g.name.data
      else []
  | None -> []

let check_general_port_spec ~scope ~loc tu_env (g : Ast.port_instance_general) =
  (match g.priority with
    | Some e -> check_numeric_expr ~scope tu_env e "port priority"
    | None -> [])
  @ check_async_only ~scope ~async:(g.kind = Async_input) g.priority
      g.queue_full
  @ (match g.size with
    | Some e -> check_numeric_expr ~scope tu_env e "port array size"
    | None -> [])
  @ check_general_port_type ~scope ~loc tu_env g

let special_port_allows_input_kind = function
  | Ast.Product_recv -> true
  | Command_recv | Command_reg | Command_resp | Event | Param_get | Param_set
  | Product_get | Product_request | Product_send | Telemetry | Text_event
  | Time_get ->
      false

(* Only a product recv port has an input kind, and it must. *)
let check_special_input_kind ~scope ~loc (s : Ast.port_instance_special) =
  (if Option.is_some s.input_kind && not (special_port_allows_input_kind s.kind)
   then
     [
       error ~scope loc
         (Fmt.str "input kind not allowed on %s port"
            (Ast.string_of_special_port_kind s.kind));
     ]
   else [])
  @
  if Option.is_none s.input_kind && special_port_allows_input_kind s.kind then
    [
      error ~scope loc
        (Fmt.str "%s port requires an input kind (sync, async, or guarded)"
           (Ast.string_of_special_port_kind s.kind));
    ]
  else []

let check_special_port_spec ~scope ~loc tu_env (s : Ast.port_instance_special) =
  let is_async = match s.input_kind with Some Async -> true | _ -> false in
  check_async_only ~scope ~async:is_async s.priority s.queue_full
  @ (match s.priority with
    | Some e -> check_numeric_expr ~scope tu_env e "special port priority"
    | None -> [])
  @ check_special_input_kind ~scope ~loc s

let check_sm_instance ~scope tu_env (comp : Ast.def_component)
    (smi : Ast.spec_state_machine_instance) =
  let sm_name = Ast.string_of_qual_ident smi.machine.data in
  let is_comp_local =
    has
      (function
        | Ast.Def_state_machine sm -> sm.name.data = sm_name | _ -> false)
      comp
  in
  (if is_comp_local then []
   else check_symbol_as State_machine ~scope tu_env smi.machine)
  @
  match smi.priority with
  | Some e ->
      check_numeric_expr ~scope tu_env e "state machine instance priority"
  | None -> []

(* Each level appears once in [limits]. *)
let check_duplicate_limits ~scope (limits : Ast.tlm_limit list) =
  duplicates ~scope ~previous:"occurrence"
    (List.map
       (fun ((kind : Ast.limit_kind Ast.node), _) ->
         ( kind.data,
           kind.loc,
           Fmt.str "duplicate %s limit" (Ast.string_of_limit_kind kind.data) ))
       limits)

(* A limit is numeric and converts to the type of its channel. *)
let check_limits ~scope tu_env (t : Ast.spec_tlm_channel) =
  check_duplicate_limits ~scope t.low
  @ check_duplicate_limits ~scope t.high
  @ List.concat_map
      (fun (_, e) ->
        match check_numeric_expr ~scope tu_env e "telemetry limit" with
        | [] -> check_converts ~scope tu_env e t.type_.data
        | diags -> diags)
      (t.low @ t.high)

let check_member ~scope ~loc tu_env (comp : Ast.def_component)
    (member : Ast.component_member) =
  match member with
  | Ast.Spec_command cmd -> check_command_spec ~scope ~loc tu_env cmd
  | Ast.Spec_event ev -> check_event_spec ~scope ~loc tu_env ev
  | Ast.Spec_param p -> (
      (match p.default with
        | Some e ->
            check_expr ~scope tu_env e
            @ check_converts ~scope tu_env e p.type_.data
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
      check_general_port_spec ~scope ~loc tu_env g
  | Ast.Spec_port_instance (Special s) ->
      check_special_port_spec ~scope ~loc tu_env s
  | Ast.Spec_internal_port ip ->
      (match ip.priority with
        | Some e -> check_numeric_expr ~scope tu_env e "internal port priority"
        | None -> [])
      @ check_no_ref_params ~scope ~loc "internal port" ip.name ip.params
      @ check_duplicate_params ~scope ip.params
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
  | _ -> []

type ids =
  | Opcode of int option
  | Param of { id : int option; set : int option; save : int option }
  | Id of int option

type sequence = Opcodes | Events | Params | Channels | Containers | Records

(* The identifiers of the members [members], with each member node. *)
let dictionary_nodes eval members =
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
      let n = Ast.unannotate ann in
      let ids =
        match n.Ast.data with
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
      Option.map (fun ids -> (n, ids)) ids)
    members

let dictionary eval members =
  List.map
    (fun ((n : _ Ast.node), ids) -> (n.data, ids))
    (dictionary_nodes eval members)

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

(* The identifiers of [members], with what they number and the specifier that
   gives them. *)
let numbered eval members =
  List.concat_map
    (fun ((n : Ast.component_member Ast.node), ids) ->
      let loc = n.loc in
      match (n.data, ids) with
      | Ast.Spec_command _, Opcode op -> [ (Opcodes, loc, op) ]
      | Ast.Spec_param _, Param { id; set; save } ->
          [ (Params, loc, id); (Opcodes, loc, set); (Opcodes, loc, save) ]
      | Ast.Spec_event _, Id id -> [ (Events, loc, id) ]
      | Ast.Spec_tlm_channel _, Id id -> [ (Channels, loc, id) ]
      | Ast.Spec_container _, Id id -> [ (Containers, loc, id) ]
      | Ast.Spec_record _, Id id -> [ (Records, loc, id) ]
      | _ -> [])
    (dictionary_nodes eval members)

let string_of_sequence = function
  | Opcodes -> "command opcode"
  | Events -> "event ID"
  | Params -> "parameter ID"
  | Channels -> "telemetry channel ID"
  | Containers -> "container ID"
  | Records -> "record ID"

let check_all_duplicate_ids ~scope tu_env members =
  duplicates ~scope ~previous:"occurrence"
    (List.filter_map
       (fun (seq, loc, id) ->
         Option.map
           (fun id ->
             ( (seq, id),
               loc,
               Fmt.str "duplicate %s 0x%X" (string_of_sequence seq) id ))
           id)
       (numbered (eval_int tu_env) members))

(* A port instance of a component or an interface, brought by the member at
   [loc]: its name, its kind if it is special, and the interface that it is
   imported from, if it is. *)
type port_member = {
  loc : Ast.loc;
  name : string;
  special : Ast.special_port_kind option;
  imported : string option;
}

(* The port instances of the members [members] of a component or an
   interface, in their order, each at its member: a port instance or an
   internal port that [classify] finds, and at an import, those of the
   interface it imports. *)
let port_members tu_env classify members =
  let port ~loc ?imported (p : Ast.spec_port_instance) =
    let special = match p with Special s -> Some s.kind | General _ -> None in
    { loc; name = (Ast.port_instance_name p).data; special; imported }
  in
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      let loc = n.Ast.loc in
      match classify n.Ast.data with
      | Some (`Port p) -> [ port ~loc p ]
      | Some (`Internal (id : Ast.ident Ast.node)) ->
          [ { loc; name = id.data; special = None; imported = None } ]
      | Some (`Import (qi : Ast.qual_ident Ast.node)) ->
          let imported = Ast.string_of_qual_ident qi.data in
          List.map
            (fun (_, (_, (p : _ Ast.node), _)) -> port ~loc ~imported p.data)
            (interface_ports tu_env qi.data)
      | None -> [])
    members

(* As fpp-check, a port interface has one port instance of each name, and one
   special port of each kind. *)
let check_port_members ~scope ports =
  let check key what =
    List.map
      (fun (p, k, first) ->
        let from =
          Option.fold ~none:"" ~some:(Fmt.str ", imported from '%s'") p.imported
        in
        duplicate ~scope ~previous:"instance" p.loc (what k ^ from) first.loc)
      (repeats key ports)
  in
  check (fun p -> [ p.name ]) (Fmt.str "duplicate port instance '%s'")
  @ check
      (fun p -> Option.to_list p.special)
      (fun k -> Fmt.str "duplicate %s port" (Ast.string_of_special_port_kind k))

let check_component_ports ~scope tu_env (comp : Ast.def_component) =
  check_port_members ~scope
    (port_members tu_env
       (function
         | Ast.Spec_port_instance p -> Some (`Port p)
         | Spec_internal_port ip -> Some (`Internal ip.name)
         | Spec_import_interface qi -> Some (`Import qi)
         | _ -> None)
       comp.members)

let check_interface_imports ~scope tu_env (comp : Ast.def_component) =
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_import_interface qi ->
          check_symbol_as Interface ~scope tu_env qi
      | _ -> [])
    comp.members

let check_import_constraints ~scope tu_env (comp : Ast.def_component) =
  check_interface_imports ~scope tu_env comp
  @ check_component_ports ~scope tu_env comp

let check_single_port_match ~scope ~loc ~general ~size
    (pm : Ast.spec_port_matching) =
  let p1 = pm.port1 in
  let p2 = pm.port2 in
  let same =
    if p1.data = p2.data then
      [
        error ~scope loc
          (Fmt.str "port matching: '%s' matched with itself" p1.data);
      ]
    else []
  in
  let undefined (p : Ast.ident Ast.node) =
    if general p.data then []
    else
      [
        error ~scope p.loc
          (Fmt.str "port matching: '%s' is not a port instance" p.data);
      ]
  in
  let size_mismatch =
    if general p1.data && general p2.data then
      match (size p1.data, size p2.data) with
      | Some s1, Some s2 when s1 <> s2 ->
          [
            error ~scope loc
              (Fmt.str "port matching: '%s' has size %d but '%s' has size %d"
                 p1.data s1 p2.data s2);
          ]
      | _ -> []
    else []
  in
  same @ undefined p1 @ undefined p2 @ size_mismatch

(* Only general ports are matched. *)
let check_port_matching ~scope tu_env (comp : Ast.def_component) =
  let general name =
    match Topology.port comp name with
    | Some { data = General _; _ } -> true
    | Some { data = Special _; _ } | None -> false
  in
  let size = Topology.port_size tu_env comp in
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      match n.Ast.data with
      | Ast.Spec_port_matching pm ->
          check_single_port_match ~scope ~loc:n.loc ~general ~size pm
      | _ -> [])
    comp.members

let check_displayable_params ~scope tu_env what (params : Ast.formal_param_list)
    =
  List.filter_map
    (fun ann ->
      let fp : Ast.formal_param = (Ast.unannotate ann).Ast.data in
      if displayable tu_env fp.type_.data then None
      else
        Some
          (errorf ~scope fp.type_.loc
             "%s parameter '%s' type is not displayable" what fp.name.data))
    params

let check_displayable_members ~scope tu_env (comp : Ast.def_component) =
  let check what (name : Ast.ident Ast.node) (tn : Ast.type_name Ast.node) =
    if displayable tu_env tn.data then []
    else
      [ errorf ~scope tn.loc "%s '%s' type is not displayable" what name.data ]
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

let check_component ~scope ~loc tu_env (comp : Ast.def_component) =
  let resolved = Topology.resolve_component tu_env comp in
  let inside = enter_module tu_env comp.name.data in
  check_port_requirements ~scope ~loc tu_env resolved
  @ List.concat_map
      (fun ann ->
        let n = Ast.unannotate ann in
        check_member ~scope ~loc:n.Ast.loc inside comp n.Ast.data)
      comp.members
  @ check_all_duplicate_ids ~scope inside comp.members
  @ check_import_constraints ~scope tu_env comp
  @ check_port_matching ~scope tu_env resolved
  @ check_displayable_members ~scope inside comp

let check_port_def ~scope (p : Ast.def_port) =
  check_duplicate_params ~scope p.params

(* As fpp-check, an interface imports another one once: a repeated import
   brings no port. *)
let check_interface ~scope tu_env (intf : Ast.def_interface) =
  let imports =
    List.filter_map
      (fun ann ->
        let n = Ast.unannotate ann in
        match n.Ast.data with
        | Ast.Import qi -> Some (ann, n.loc, qi)
        | Ast.Port_instance _ -> None)
      intf.members
  in
  let repeated =
    repeats
      (fun (_, _, (qi : Ast.qual_ident Ast.node)) ->
        [ Ast.string_of_qual_ident qi.data ])
      imports
  in
  let once =
    List.filter
      (fun ann ->
        not (List.exists (fun ((a, _, _), _, _) -> a == ann) repeated))
      intf.members
  in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Port_instance (General g) -> (
          match g.port with
          | Some qi -> check_symbol_as Port ~scope tu_env qi
          | None -> [])
      | Ast.Import qi -> check_symbol_as Interface ~scope tu_env qi
      | _ -> [])
    intf.members
  @ List.map
      (fun ((_, loc, (qi : Ast.qual_ident Ast.node)), _, (_, first, _)) ->
        duplicate ~scope ~previous:"occurrence" loc
          (Fmt.str "duplicate interface import '%s'"
             (Ast.string_of_qual_ident qi.data))
          first)
      repeated
  @ check_port_members ~scope
      (port_members tu_env
         (function
           | Ast.Port_instance p -> Some (`Port p)
           | Import qi -> Some (`Import qi))
         once)

let check_definition ~scope env (n : Ast.module_member Ast.node) =
  match n.data with
  | Ast.Def_component c ->
      check_component
        ~scope:(scope @ [ (`Component, c.name.data) ])
        ~loc:n.loc env c
  | Ast.Def_port p -> check_port_def ~scope p
  | Ast.Def_interface i -> check_interface ~scope env i
  | _ -> []

let run ~scope tu_env members = in_scopes check_definition ~scope tu_env members
