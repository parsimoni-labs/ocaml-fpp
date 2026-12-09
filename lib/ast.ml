type loc = {
  file : string;
  line : int;
  col : int;
  included_at : loc option;
  expanded_at : loc option;
}

let dummy_loc =
  { file = "<none>"; line = 0; col = 0; included_at = None; expanded_at = None }

let rec pp_loc ppf l =
  Fmt.pf ppf "%s:%d:%d" l.file l.line l.col;
  Option.iter (Fmt.pf ppf ", included at %a" pp_loc) l.included_at;
  Option.iter (Fmt.pf ppf ", expanded at %a" pp_loc) l.expanded_at

let rec tu_loc l =
  match (l.expanded_at, l.included_at) with
  | Some e, _ -> tu_loc e
  | None, Some i -> tu_loc i
  | None, None -> l

type 'a node = { loc : loc; data : 'a }

let node loc data = { loc; data }
let unnode n = n.data

type 'a annotated = string list * 'a * string list

let unannotate (_, x, _) = x

type ident = string

type qual_ident =
  | Unqualified of ident node
  | Absolute of ident node
  | Qualified of qual_ident node * ident node

type literal =
  | Int of string
  | Float of string
  | String of string
  | Bool of bool

type binop = Add | Sub | Mul | Div | Lshift | Rshift
type unop = Minus
type type_int = I8 | I16 | I32 | I64 | U8 | U16 | U32 | U64
type type_float = F32 | F64

type expr =
  | Array of expr node list
  | Binop of expr node * binop * expr node
  | Dot of expr node * ident node
  | Ident of ident node
  | Absolute_ident of ident node
  | Literal of literal
  | Paren of expr node
  | Sizeof of type_name node
  | Struct of struct_member node list
  | Subscript of expr node * expr node
  | Unop of unop * expr node

and struct_member = { name : ident node; value : expr node }

and type_name =
  | Bool
  | Float of type_float
  | Int of type_int
  | String of expr node option
  | Qual of qual_ident node

type param_kind = Value | Ref

type formal_param = {
  kind : param_kind;
  name : ident node;
  type_ : type_name node;
}

type formal_param_list = formal_param node annotated list
type def_abs_type = { name : ident node }

type def_alias_type = {
  name : ident node;
  type_ : type_name node;
  dictionary : bool;
}

type def_array = {
  name : ident node;
  size : expr node;
  elt_type : type_name node;
  default : expr node option;
  format : string node option;
  dictionary : bool;
}

type def_enum_constant = { name : ident node; value : expr node option }

type def_enum = {
  name : ident node;
  type_ : type_name node option;
  constants : def_enum_constant node annotated list;
  default : expr node option;
  dictionary : bool;
}

type struct_type_member = {
  name : ident node;
  type_ : type_name node;
  size : expr node option;
  format : string node option;
}

type def_struct = {
  name : ident node;
  members : struct_type_member node annotated list;
  default : expr node option;
  dictionary : bool;
}

type def_constant = {
  name : ident node;
  value : expr node;
  type_ : type_name node option;
  dictionary : bool;
}

type def_port = {
  name : ident node;
  params : formal_param_list;
  return : type_name node option;
}

type queue_full = Assert | Block | Drop | Hook
type general_port_kind = Async_input | Guarded_input | Sync_input | Output

type port_instance_general = {
  kind : general_port_kind;
  name : ident node;
  size : expr node option;
  port : qual_ident node option;
  priority : expr node option;
  queue_full : queue_full node option;
}

type special_port_kind =
  | Command_recv
  | Command_reg
  | Command_resp
  | Event
  | Param_get
  | Param_set
  | Product_get
  | Product_recv
  | Product_request
  | Product_send
  | Telemetry
  | Text_event
  | Time_get

type special_input_kind = Async | Guarded | Sync

type port_instance_special = {
  input_kind : special_input_kind option;
  kind : special_port_kind;
  name : ident node;
  priority : expr node option;
  queue_full : queue_full node option;
}

type spec_port_instance =
  | General of port_instance_general
  | Special of port_instance_special

type spec_internal_port = {
  name : ident node;
  params : formal_param_list;
  priority : expr node option;
  queue_full : queue_full node option;
}

type spec_port_matching = { port1 : ident node; port2 : ident node }
type command_kind = Async | Guarded | Sync

type spec_command = {
  kind : command_kind;
  name : ident node;
  params : formal_param_list;
  opcode : expr node option;
  priority : expr node option;
  queue_full : queue_full node option;
}

type spec_param = {
  name : ident node;
  type_ : type_name node;
  default : expr node option;
  id : expr node option;
  set_opcode : expr node option;
  save_opcode : expr node option;
  external_ : bool;
}

type tlm_update = On_change | Always
type limit_kind = Red | Orange | Yellow
type tlm_limit = limit_kind node * expr node

type spec_tlm_channel = {
  name : ident node;
  type_ : type_name node;
  id : expr node option;
  update : tlm_update option;
  format : string node option;
  low : tlm_limit list;
  high : tlm_limit list;
}

type event_severity =
  | Activity_high
  | Activity_low
  | Command
  | Diagnostic
  | Fatal
  | Warning_high
  | Warning_low

type event_throttle = { count : expr node; every : expr node option }

type spec_event = {
  name : ident node;
  params : formal_param_list;
  severity : event_severity;
  id : expr node option;
  format : string node;
  throttle : event_throttle option;
}

type spec_container = {
  name : ident node;
  id : expr node option;
  default_priority : expr node option;
}

type spec_record = {
  name : ident node;
  type_ : type_name node;
  array : bool;
  id : expr node option;
}

type transition_expr = { actions : ident node list; target : qual_ident node }

type transition_or_do =
  | Transition of transition_expr node
  | Do of ident node list

type state_member =
  | Def_choice of def_choice
  | Def_state of def_state
  | Entry of ident node list
  | Exit of ident node list
  | Initial of transition_expr node
  | Transition of spec_state_transition
  | Include of string node

and spec_state_transition = {
  signal : ident node;
  guard : ident node option;
  action : transition_or_do;
}

and def_choice = {
  name : ident node;
  guard : ident node;
  if_ : transition_expr node;
  else_ : transition_expr node;
}

and def_state = {
  name : ident node;
  members : state_member node annotated list;
}

type def_action = { name : ident node; type_ : type_name node option }
type def_guard = { name : ident node; type_ : type_name node option }
type def_signal = { name : ident node; type_ : type_name node option }
type spec_initial_transition = transition_expr node

type state_machine_member =
  | Def_abs_type of def_abs_type
  | Def_action of def_action
  | Def_alias_type of def_alias_type
  | Def_array of def_array
  | Def_choice of def_choice
  | Def_constant of def_constant
  | Def_enum of def_enum
  | Def_guard of def_guard
  | Def_signal of def_signal
  | Def_state of def_state
  | Def_struct of def_struct
  | Initial of spec_initial_transition
  | Include of string node

type def_state_machine = {
  name : ident node;
  members : state_machine_member node annotated list option;
}

type spec_state_machine_instance = {
  name : ident node;
  machine : qual_ident node;
  priority : expr node option;
  queue_full : queue_full node option;
}

type component_kind = Active | Passive | Queued

type component_member =
  | Def_abs_type of def_abs_type
  | Def_alias_type of def_alias_type
  | Def_array of def_array
  | Def_constant of def_constant
  | Def_enum of def_enum
  | Def_state_machine of def_state_machine
  | Def_struct of def_struct
  | Spec_command of spec_command
  | Spec_container of spec_container
  | Spec_event of spec_event
  | Spec_internal_port of spec_internal_port
  | Spec_param of spec_param
  | Spec_port_instance of spec_port_instance
  | Spec_port_matching of spec_port_matching
  | Spec_record of spec_record
  | Spec_sm_instance of spec_state_machine_instance
  | Spec_tlm_channel of spec_tlm_channel
  | Spec_include of string node
  | Spec_import_interface of qual_ident node

type def_component = {
  kind : component_kind;
  name : ident node;
  members : component_member node annotated list;
}

type spec_init = { phase : expr node; code : string node }

type def_component_instance = {
  name : ident node;
  component : qual_ident node;
  base_id : expr node;
  impl_type : string node option;
  file : string node option;
  queue_size : expr node option;
  stack_size : expr node option;
  priority : expr node option;
  cpu : expr node option;
  init : spec_init node annotated list;
}

type port_instance_id = { component : qual_ident node; port : ident node }

type connection = {
  unmatched : bool;
  from_port : port_instance_id node;
  from_index : expr node option;
  to_port : port_instance_id node;
  to_index : expr node option;
}

type graph_pattern_kind =
  | Command
  | Event
  | Health
  | Param
  | Telemetry
  | Text_event
  | Time

type spec_connection_graph =
  | Direct of {
      graph_name : ident node;
      graph_connections : connection node annotated list;
    }
  | Pattern of {
      pattern_kind : graph_pattern_kind;
      pattern_source : qual_ident node;
      pattern_targets : qual_ident node list;
    }

type spec_comp_instance = {
  instance : qual_ident node;
  params : (ident node * expr node) list;
}

type tlm_packet = {
  name : ident node;
  id : expr node option;
  group : expr node;
  channels : qual_ident node list;
}

type tlm_packet_set_member = Packet of tlm_packet | Include of string node

type spec_tlm_packet_set = {
  name : ident node;
  members : tlm_packet_set_member node annotated list;
  omit : qual_ident node list;
}

type topology_port = { name : ident node; port : port_instance_id node }

type topology_member =
  | Comp_instance of spec_comp_instance
  | Connection_graph of spec_connection_graph
  | Include of string node
  | Port of topology_port
  | Tlm_packet_set of spec_tlm_packet_set
  | Top_import of qual_ident node

type def_topology = {
  deployment : bool;
  name : ident node;
  implements : qual_ident node list;
  members : topology_member node annotated list;
}

type def_system = { name : ident node; topology : qual_ident node }

type loc_spec_kind =
  | Component
  | Component_instance
  | Constant
  | Interface
  | Port
  | State_machine
  | System
  | Template
  | Topology
  | Type
  | Dictionary_type
  | Dictionary_constant

type spec_loc = {
  kind : loc_spec_kind;
  name : qual_ident node;
  path : string node;
}

type interface_member =
  | Port_instance of spec_port_instance
  | Import of qual_ident node

type def_interface = {
  name : ident node;
  members : interface_member node annotated list;
}

type template_param =
  | Constant_param of { name : ident node; type_ : type_name node }
  | Instance_param of { name : ident node; interface : qual_ident node }
  | Type_param of ident node

type template_arg =
  | Constant_arg of expr node
  | Instance_arg of qual_ident node
  | Type_arg of type_name node

type module_member =
  | Def_abs_type of def_abs_type
  | Def_alias_type of def_alias_type
  | Def_array of def_array
  | Def_component of def_component
  | Def_component_instance of def_component_instance
  | Def_constant of def_constant
  | Def_enum of def_enum
  | Def_interface of def_interface
  | Def_module of def_module
  | Def_module_template of def_module_template
  | Def_port of def_port
  | Def_state_machine of def_state_machine
  | Def_struct of def_struct
  | Def_system of def_system
  | Def_topology of def_topology
  | Spec_include of string node
  | Spec_loc of spec_loc
  | Spec_template_expand of spec_template_expand

and def_module_template = {
  name : ident node;
  params : template_param node annotated list;
  members : module_member node annotated list;
}

and spec_template_expand = {
  template : qual_ident node;
  args : template_arg node list;
  members : module_member node annotated list option;
}

and def_module = {
  name : ident node;
  members : module_member node annotated list;
}

type translation_unit = { tu_members : module_member node annotated list }

let list_of_qual_ident qi =
  let rec go acc = function
    | Unqualified id | Absolute id -> id :: acc
    | Qualified (q, id) -> go (id :: acc) q.data
  in
  go [] qi

let rec is_absolute = function
  | Unqualified _ -> false
  | Absolute _ -> true
  | Qualified (q, _) -> is_absolute q.data

let string_of_type_int = function
  | I8 -> "I8"
  | I16 -> "I16"
  | I32 -> "I32"
  | I64 -> "I64"
  | U8 -> "U8"
  | U16 -> "U16"
  | U32 -> "U32"
  | U64 -> "U64"

let string_of_type_float = function F32 -> "F32" | F64 -> "F64"

let string_of_limit_kind = function
  | Red -> "red"
  | Orange -> "orange"
  | Yellow -> "yellow"

let string_of_component_kind = function
  | Active -> "active"
  | Passive -> "passive"
  | Queued -> "queued"

let string_of_special_port_kind = function
  | Command_recv -> "command recv"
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

let string_of_graph_pattern_kind : graph_pattern_kind -> string = function
  | Command -> "command"
  | Event -> "event"
  | Health -> "health"
  | Param -> "param"
  | Telemetry -> "telemetry"
  | Text_event -> "text event"
  | Time -> "time"

let string_of_qual_ident qi =
  String.concat "." (List.map unnode (list_of_qual_ident qi))

let rec qual_ident_of_expr e =
  match e.data with
  | Ident id -> Some (Unqualified id)
  | Absolute_ident id -> Some (Absolute id)
  | Dot (inner, id) ->
      Option.map
        (fun q -> Qualified ({ inner with data = q }, id))
        (qual_ident_of_expr inner)
  | _ -> None

let rec expr_of_qual_ident = function
  | Unqualified id -> Ident id
  | Absolute id -> Absolute_ident id
  | Qualified (q, id) -> Dot ({ q with data = expr_of_qual_ident q.data }, id)

let int_literal e =
  match e.data with
  | Literal (Int s) -> (
      (* [int_of_string] reads a hexadecimal literal past [max_int] as a
         negative integer. *)
      match int_of_string_opt s with
      | Some n when n >= 0 -> Some n
      | _ -> None)
  | _ -> None

let in_modules ms =
  let rec go path ms =
    List.concat_map
      (fun ((_, m, _) as member) ->
        (path, member)
        ::
        (match m.data with
        | Def_module d -> go (path @ [ d.name.data ]) d.members
        | _ -> []))
      ms
  in
  go [] ms

let port_instance_name = function General g -> g.name | Special s -> s.name

let split_name n =
  match String.rindex_opt n '.' with
  | Some i ->
      ( String.split_on_char '.' (String.sub n 0 i),
        String.sub n (i + 1) (String.length n - i - 1) )
  | None -> ([], n)

let qual_ident_of_path loc = function
  | [] -> invalid_arg "qual_ident_of_path: empty path"
  | x :: rest ->
      List.fold_left
        (fun q y -> Qualified (node loc q, node loc y))
        (Absolute (node loc x))
        rest

let qual_ident_of_list = function
  | [] -> invalid_arg "qual_ident_of_list: empty list"
  | id :: rest ->
      List.fold_left
        (fun acc id -> Qualified (node id.loc acc, id))
        (Unqualified id) rest

type group =
  [ `Component
  | `Instance
  | `Interface
  | `Port
  | `State_machine
  | `System
  | `Template
  | `Type
  | `Value ]

type scope = Named of ident node | Enum of def_enum

type mapper = {
  location : loc -> loc;
  expr : mapper -> expr node -> expr node;
  type_name : mapper -> type_name node -> type_name node;
  qual_ident : mapper -> group -> qual_ident node -> qual_ident node;
  enter : mapper -> scope -> mapper;
  module_member : mapper -> module_member -> module_member;
  component_member : mapper -> component_member -> component_member;
  state_machine_member : mapper -> state_machine_member -> state_machine_member;
  topology_member : mapper -> topology_member -> topology_member;
}

(* The slots of a node are mapped in source order, so that a mapper that
   records what it visits records it in that order. *)

let map_node m f (n : _ node) = { loc = m.location n.loc; data = f n.data }
let leaf m n = map_node m Fun.id n

let map_members m f l =
  List.map (fun (pre, n, post) -> (pre, map_node m f n, post)) l

let ex m e = m.expr m e
let exo m = Option.map (ex m)
let ty m t = m.type_name m t
let qi m g q = m.qual_ident m g q
let str m = Option.map (leaf m)

let rec qual_ident_data m = function
  | Unqualified x -> Unqualified (leaf m x)
  | Absolute x -> Absolute (leaf m x)
  | Qualified (q, x) -> Qualified (map_node m (qual_ident_data m) q, leaf m x)

(* A name that is not a use in a name group: a state of a state machine, or
   the name of a location specifier. *)
let local m q = map_node m (qual_ident_data m) q

let default_expr m e =
  map_node m
    (function
      | Array es -> Array (List.map (ex m) es)
      | Binop (l, op, r) ->
          let l = ex m l in
          Binop (l, op, ex m r)
      | Dot (e, x) -> Dot (ex m e, leaf m x)
      | Ident x -> Ident (leaf m x)
      | Absolute_ident x -> Absolute_ident (leaf m x)
      | Literal _ as e -> e
      | Paren e -> Paren (ex m e)
      | Sizeof t -> Sizeof (ty m t)
      | Struct ms ->
          Struct
            (List.map
               (map_node m (fun (s : struct_member) : struct_member ->
                    { name = leaf m s.name; value = ex m s.value }))
               ms)
      | Subscript (e, i) ->
          let e = ex m e in
          Subscript (e, ex m i)
      | Unop (op, e) -> Unop (op, ex m e))
    e

let default_type_name m t =
  map_node m
    (function
      | (Bool | Float _ | Int _) as t -> t
      | String e -> String (exo m e)
      | Qual q -> Qual (qi m `Type q))
    t

let formal_params m ps =
  map_members m
    (fun (p : formal_param) ->
      { p with name = leaf m p.name; type_ = ty m p.type_ })
    ps

let def_abs_type m (d : def_abs_type) = { name = leaf m d.name }

let def_alias_type m (d : def_alias_type) =
  { d with name = leaf m d.name; type_ = ty m d.type_ }

let def_array m (d : def_array) =
  let size = ex m d.size in
  let elt_type = ty m d.elt_type in
  let default = exo m d.default in
  {
    d with
    name = leaf m d.name;
    size;
    elt_type;
    default;
    format = str m d.format;
  }

let def_enum m (d : def_enum) =
  let type_ = Option.map (ty m) d.type_ in
  let inside = m.enter m (Enum d) in
  let constants =
    map_members m
      (fun (c : def_enum_constant) : def_enum_constant ->
        { name = leaf m c.name; value = exo inside c.value })
      d.constants
  in
  let default = exo inside d.default in
  { d with name = leaf m d.name; type_; constants; default }

let def_struct m (d : def_struct) =
  let members =
    map_members m
      (fun (s : struct_type_member) : struct_type_member ->
        let size = exo m s.size in
        let type_ = ty m s.type_ in
        { name = leaf m s.name; type_; size; format = str m s.format })
      d.members
  in
  let default = exo m d.default in
  { d with name = leaf m d.name; members; default }

let def_constant m (d : def_constant) =
  {
    d with
    name = leaf m d.name;
    value = ex m d.value;
    type_ = Option.map (ty m) d.type_;
  }

let def_port m (d : def_port) : def_port =
  let params = formal_params m d.params in
  { name = leaf m d.name; params; return = Option.map (ty m) d.return }

let port_instance m : spec_port_instance -> spec_port_instance = function
  | General g ->
      let size = exo m g.size in
      let priority = exo m g.priority in
      General
        {
          g with
          name = leaf m g.name;
          size;
          port = Option.map (qi m `Port) g.port;
          priority;
          queue_full = str m g.queue_full;
        }
  | Special s ->
      Special
        {
          s with
          name = leaf m s.name;
          priority = exo m s.priority;
          queue_full = str m s.queue_full;
        }

let transition m t =
  map_node m
    (fun (t : transition_expr) ->
      { actions = List.map (leaf m) t.actions; target = local m t.target })
    t

let def_choice m (c : def_choice) : def_choice =
  {
    name = leaf m c.name;
    guard = leaf m c.guard;
    if_ = transition m c.if_;
    else_ = transition m c.else_;
  }

let rec state_member m : state_member -> state_member = function
  | Def_choice c -> Def_choice (def_choice m c)
  | Def_state s -> Def_state (def_state m s)
  | Entry a -> Entry (List.map (leaf m) a)
  | Exit a -> Exit (List.map (leaf m) a)
  | Initial t -> Initial (transition m t)
  | Transition t ->
      let action : transition_or_do =
        match t.action with
        | Transition t -> Transition (transition m t)
        | Do a -> Do (List.map (leaf m) a)
      in
      Transition { signal = leaf m t.signal; guard = str m t.guard; action }
  | Include s -> Include (leaf m s)

and def_state m (s : def_state) : def_state =
  { name = leaf m s.name; members = map_members m (state_member m) s.members }

let default_state_machine_member m :
    state_machine_member -> state_machine_member =
  let typed name type_ = (leaf m name, Option.map (ty m) type_) in
  function
  | Def_abs_type d -> Def_abs_type (def_abs_type m d)
  | Def_action d ->
      let name, type_ = typed d.name d.type_ in
      Def_action { name; type_ }
  | Def_alias_type d -> Def_alias_type (def_alias_type m d)
  | Def_array d -> Def_array (def_array m d)
  | Def_choice c -> Def_choice (def_choice m c)
  | Def_constant d -> Def_constant (def_constant m d)
  | Def_enum d -> Def_enum (def_enum m d)
  | Def_guard d ->
      let name, type_ = typed d.name d.type_ in
      Def_guard { name; type_ }
  | Def_signal d ->
      let name, type_ = typed d.name d.type_ in
      Def_signal { name; type_ }
  | Def_state s -> Def_state (def_state m s)
  | Def_struct d -> Def_struct (def_struct m d)
  | Initial t -> Initial (transition m t)
  | Include s -> Include (leaf m s)

let def_state_machine m (d : def_state_machine) : def_state_machine =
  let inside = m.enter m (Named d.name) in
  {
    name = leaf m d.name;
    members =
      Option.map
        (map_members inside (inside.state_machine_member inside))
        d.members;
  }

let spec_command m (c : spec_command) =
  let params = formal_params m c.params in
  let opcode = exo m c.opcode in
  let priority = exo m c.priority in
  {
    c with
    name = leaf m c.name;
    params;
    opcode;
    priority;
    queue_full = str m c.queue_full;
  }

let spec_event m (e : spec_event) =
  let params = formal_params m e.params in
  let id = exo m e.id in
  let throttle =
    Option.map
      (fun (t : event_throttle) : event_throttle ->
        let count = ex m t.count in
        { count; every = exo m t.every })
      e.throttle
  in
  {
    e with
    name = leaf m e.name;
    params;
    id;
    format = leaf m e.format;
    throttle;
  }

let spec_param m (p : spec_param) =
  let type_ = ty m p.type_ in
  let default = exo m p.default in
  let id = exo m p.id in
  let set_opcode = exo m p.set_opcode in
  {
    p with
    name = leaf m p.name;
    type_;
    default;
    id;
    set_opcode;
    save_opcode = exo m p.save_opcode;
  }

let spec_tlm_channel m (t : spec_tlm_channel) =
  let limits =
    List.map (fun (k, e) ->
        let k = leaf m k in
        (k, ex m e))
  in
  let type_ = ty m t.type_ in
  let id = exo m t.id in
  let low = limits t.low in
  {
    t with
    name = leaf m t.name;
    type_;
    id;
    format = str m t.format;
    low;
    high = limits t.high;
  }

let default_component_member m : component_member -> component_member = function
  | Def_abs_type d -> Def_abs_type (def_abs_type m d)
  | Def_alias_type d -> Def_alias_type (def_alias_type m d)
  | Def_array d -> Def_array (def_array m d)
  | Def_constant d -> Def_constant (def_constant m d)
  | Def_enum d -> Def_enum (def_enum m d)
  | Def_state_machine d -> Def_state_machine (def_state_machine m d)
  | Def_struct d -> Def_struct (def_struct m d)
  | Spec_command c -> Spec_command (spec_command m c)
  | Spec_container c ->
      let id = exo m c.id in
      Spec_container
        {
          name = leaf m c.name;
          id;
          default_priority = exo m c.default_priority;
        }
  | Spec_event e -> Spec_event (spec_event m e)
  | Spec_internal_port p ->
      let params = formal_params m p.params in
      Spec_internal_port
        {
          name = leaf m p.name;
          params;
          priority = exo m p.priority;
          queue_full = str m p.queue_full;
        }
  | Spec_param p -> Spec_param (spec_param m p)
  | Spec_port_instance p -> Spec_port_instance (port_instance m p)
  | Spec_port_matching p ->
      Spec_port_matching { port1 = leaf m p.port1; port2 = leaf m p.port2 }
  | Spec_record r ->
      let type_ = ty m r.type_ in
      Spec_record { r with name = leaf m r.name; type_; id = exo m r.id }
  | Spec_sm_instance i ->
      Spec_sm_instance
        {
          name = leaf m i.name;
          machine = qi m `State_machine i.machine;
          priority = exo m i.priority;
          queue_full = str m i.queue_full;
        }
  | Spec_tlm_channel t -> Spec_tlm_channel (spec_tlm_channel m t)
  | Spec_include s -> Spec_include (leaf m s)
  | Spec_import_interface q -> Spec_import_interface (qi m `Interface q)

let def_component m (c : def_component) =
  let inside = m.enter m (Named c.name) in
  {
    c with
    name = leaf m c.name;
    members = map_members inside (inside.component_member inside) c.members;
  }

let def_component_instance m (i : def_component_instance) :
    def_component_instance =
  let base_id = ex m i.base_id in
  let queue_size = exo m i.queue_size in
  let stack_size = exo m i.stack_size in
  let priority = exo m i.priority in
  let cpu = exo m i.cpu in
  let init =
    map_members m
      (fun (s : spec_init) -> { phase = ex m s.phase; code = leaf m s.code })
      i.init
  in
  {
    name = leaf m i.name;
    component = qi m `Component i.component;
    base_id;
    impl_type = str m i.impl_type;
    file = str m i.file;
    queue_size;
    stack_size;
    priority;
    cpu;
    init;
  }

let port_instance_id m =
  map_node m (fun (p : port_instance_id) : port_instance_id ->
      { component = qi m `Instance p.component; port = leaf m p.port })

let connection m (c : connection) =
  let from_index = exo m c.from_index in
  {
    c with
    from_port = port_instance_id m c.from_port;
    from_index;
    to_port = port_instance_id m c.to_port;
    to_index = exo m c.to_index;
  }

let tlm_packet_set_member m : tlm_packet_set_member -> tlm_packet_set_member =
  function
  | Packet p ->
      let id = exo m p.id in
      Packet
        {
          name = leaf m p.name;
          id;
          group = ex m p.group;
          channels = List.map (qi m `Instance) p.channels;
        }
  | Include s -> Include (leaf m s)

let default_topology_member m : topology_member -> topology_member = function
  | Comp_instance c ->
      Comp_instance
        {
          instance = qi m `Instance c.instance;
          params =
            List.map
              (fun (x, e) ->
                let x = leaf m x in
                (x, ex m e))
              c.params;
        }
  | Connection_graph (Direct g) ->
      Connection_graph
        (Direct
           {
             graph_name = leaf m g.graph_name;
             graph_connections =
               map_members m (connection m) g.graph_connections;
           })
  | Connection_graph (Pattern p) ->
      Connection_graph
        (Pattern
           {
             p with
             pattern_source = qi m `Instance p.pattern_source;
             pattern_targets = List.map (qi m `Instance) p.pattern_targets;
           })
  | Include s -> Include (leaf m s)
  | Port p -> Port { name = leaf m p.name; port = port_instance_id m p.port }
  | Tlm_packet_set s ->
      Tlm_packet_set
        {
          name = leaf m s.name;
          members = map_members m (tlm_packet_set_member m) s.members;
          omit = List.map (qi m `Instance) s.omit;
        }
  | Top_import q -> Top_import (qi m `Instance q)

let def_topology m (t : def_topology) =
  {
    t with
    name = leaf m t.name;
    implements = List.map (qi m `Interface) t.implements;
    members = map_members m (m.topology_member m) t.members;
  }

let def_interface m (i : def_interface) : def_interface =
  {
    name = leaf m i.name;
    members =
      map_members m
        (function
          | Port_instance p -> Port_instance (port_instance m p)
          | Import q -> Import (qi m `Interface q))
        i.members;
  }

let template_param m : template_param -> template_param = function
  | Constant_param p ->
      Constant_param { name = leaf m p.name; type_ = ty m p.type_ }
  | Instance_param p ->
      Instance_param
        { name = leaf m p.name; interface = qi m `Interface p.interface }
  | Type_param n -> Type_param (leaf m n)

let template_arg m : template_arg -> template_arg = function
  | Constant_arg e -> Constant_arg (ex m e)
  | Instance_arg q -> Instance_arg (qi m `Instance q)
  | Type_arg t -> Type_arg (ty m t)

(* The members of a template land in the module of each expansion, so they
   enter no scope. *)
let default_module_member m : module_member -> module_member = function
  | Def_abs_type d -> Def_abs_type (def_abs_type m d)
  | Def_alias_type d -> Def_alias_type (def_alias_type m d)
  | Def_array d -> Def_array (def_array m d)
  | Def_component d -> Def_component (def_component m d)
  | Def_component_instance d ->
      Def_component_instance (def_component_instance m d)
  | Def_constant d -> Def_constant (def_constant m d)
  | Def_enum d -> Def_enum (def_enum m d)
  | Def_interface d -> Def_interface (def_interface m d)
  | Def_module d ->
      let inside = m.enter m (Named d.name) in
      Def_module
        {
          name = leaf m d.name;
          members = map_members inside (inside.module_member inside) d.members;
        }
  | Def_module_template t ->
      let params = map_members m (template_param m) t.params in
      Def_module_template
        {
          name = leaf m t.name;
          params;
          members = map_members m (m.module_member m) t.members;
        }
  | Def_port d -> Def_port (def_port m d)
  | Def_state_machine d -> Def_state_machine (def_state_machine m d)
  | Def_struct d -> Def_struct (def_struct m d)
  | Def_system s ->
      Def_system { name = leaf m s.name; topology = qi m `Instance s.topology }
  | Def_topology d -> Def_topology (def_topology m d)
  | Spec_include s -> Spec_include (leaf m s)
  | Spec_loc l ->
      Spec_loc { l with name = local m l.name; path = leaf m l.path }
  | Spec_template_expand e ->
      let args = List.map (map_node m (template_arg m)) e.args in
      Spec_template_expand
        {
          template = qi m `Template e.template;
          args;
          members = Option.map (map_members m (m.module_member m)) e.members;
        }

let default_mapper =
  {
    location = Fun.id;
    expr = default_expr;
    type_name = default_type_name;
    qual_ident = (fun m _ q -> local m q);
    enter = (fun m _ -> m);
    module_member = default_module_member;
    component_member = default_component_member;
    state_machine_member = default_state_machine_member;
    topology_member = default_topology_member;
  }

let scope_name = function Named id -> id.data | Enum e -> e.name.data

type operand =
  | Expr of expr node
  | Type_name of type_name node
  | Enum_expr of def_enum * expr node

(* The operands of a member are the expressions and type names of its slots,
   past those of the definitions that it holds, which are members of their
   own, and of the parameter overrides of the instances of a topology, whose
   names can stand for OCaml values, such as [None]. The arguments of a template expansion are
   checked once it is expanded, and the type of a constant is that of the
   template parameter that it binds, whose operands are in the template. *)
let operands = function
  | Spec_template_expand _ -> []
  | member ->
      let member =
        match member with
        | Def_constant c -> Def_constant { c with type_ = None }
        | m -> m
      in
      let found = ref [] in
      let add o x =
        found := o :: !found;
        x
      in
      let rec mapper enum =
        {
          default_mapper with
          expr =
            (fun _ e ->
              add
                (match enum with None -> Expr e | Some d -> Enum_expr (d, e))
                e);
          type_name = (fun _ t -> add (Type_name t) t);
          enter = (fun m -> function Enum d -> mapper (Some d) | Named _ -> m);
          module_member = (fun _ m -> m);
          component_member =
            (fun m -> function
              | ( Def_abs_type _ | Def_alias_type _ | Def_array _
                | Def_constant _ | Def_enum _ | Def_state_machine _
                | Def_struct _ ) as d ->
                  d
              | s -> default_component_member m s);
          state_machine_member =
            (fun m -> function
              | (Def_action _ | Def_guard _ | Def_signal _) as s ->
                  default_state_machine_member m s
              | d -> d);
          topology_member =
            (fun m -> function
              | Comp_instance _ as i -> i | t -> default_topology_member m t);
        }
      in
      ignore (default_module_member (mapper None) member);
      List.rev !found

type use = Name_use of qual_ident node | Type_use of type_name node

(* The uses of [x], which [visit] maps with a mapper, in source order: a name
   that an expression spells, whose qualifiers are not uses of their own, and
   each type name, before the uses of its size. *)
let uses visit x =
  let found = ref [] in
  let add u = found := u :: !found in
  let m =
    {
      default_mapper with
      expr =
        (fun m e ->
          match qual_ident_of_expr e with
          | Some qi ->
              add (Name_use (node e.loc qi));
              e
          | None -> default_mapper.expr m e);
      type_name =
        (fun m t ->
          add (Type_use t);
          default_mapper.type_name m t);
    }
  in
  ignore (visit m x);
  List.rev !found

let expr_uses e = uses (fun m -> m.expr m) e
let type_uses t = uses (fun m -> m.type_name m) t
