(** Location erasure. *)

open Ast

module Map (L : sig
  val loc : loc -> loc
end) =
struct
  let node f (n : _ node) = { loc = L.loc n.loc; data = f n.data }
  let leaf n = node Fun.id n
  let ann f (pre, x, post) = (pre, f x, post)
  let opt = Option.map
  let list = List.map

  let rec qual_ident = function
    | Unqualified x -> Unqualified (leaf x)
    | Absolute x -> Absolute (leaf x)
    | Qualified (q, x) -> Qualified (node qual_ident q, leaf x)

  let qi = node qual_ident

  let rec expr : expr -> expr = function
    | Array es -> Array (list ex es)
    | Binop (l, op, r) -> Binop (ex l, op, ex r)
    | Dot (e, x) -> Dot (ex e, leaf x)
    | Ident x -> Ident (leaf x)
    | Absolute_ident x -> Absolute_ident (leaf x)
    | Literal _ as e -> e
    | Paren e -> Paren (ex e)
    | Sizeof t -> Sizeof (ty t)
    | Struct ms ->
        Struct
          (list
             (node (fun (m : struct_member) : struct_member ->
                  { name = leaf m.name; value = ex m.value }))
             ms)
    | Subscript (e, i) -> Subscript (ex e, ex i)
    | Unop (op, e) -> Unop (op, ex e)

  and ex e = node expr e

  and type_name : type_name -> type_name = function
    | (Bool | Float _ | Int _) as t -> t
    | String e -> String (opt ex e)
    | Qual q -> Qual (qi q)

  and ty t = node type_name t

  let exo = opt ex
  let str = leaf
  let stro = opt leaf

  let formal_params ps =
    list
      (ann
         (node (fun (p : formal_param) ->
              { p with name = leaf p.name; type_ = ty p.type_ })))
      ps

  let abs_type (d : def_abs_type) = { name = leaf d.name }

  let alias_type (d : def_alias_type) =
    { d with name = leaf d.name; type_ = ty d.type_ }

  let def_array (d : def_array) =
    {
      d with
      name = leaf d.name;
      size = ex d.size;
      elt_type = ty d.elt_type;
      default = exo d.default;
      format = stro d.format;
    }

  let def_enum (d : def_enum) =
    {
      d with
      name = leaf d.name;
      type_ = opt ty d.type_;
      constants =
        list
          (ann
             (node (fun (c : def_enum_constant) : def_enum_constant ->
                  { name = leaf c.name; value = exo c.value })))
          d.constants;
      default = exo d.default;
    }

  let def_struct (d : def_struct) =
    {
      d with
      name = leaf d.name;
      members =
        list
          (ann
             (node (fun (m : struct_type_member) : struct_type_member ->
                  {
                    name = leaf m.name;
                    type_ = ty m.type_;
                    size = exo m.size;
                    format = stro m.format;
                  })))
          d.members;
      default = exo d.default;
    }

  let def_constant (d : def_constant) =
    { d with name = leaf d.name; value = ex d.value }

  let def_port (d : def_port) : def_port =
    {
      name = leaf d.name;
      params = formal_params d.params;
      return = opt ty d.return;
    }

  let qf = opt leaf

  let port_instance : spec_port_instance -> spec_port_instance = function
    | General g ->
        General
          {
            g with
            name = leaf g.name;
            size = exo g.size;
            port = opt qi g.port;
            priority = exo g.priority;
            queue_full = qf g.queue_full;
          }
    | Special s ->
        Special
          {
            s with
            name = leaf s.name;
            priority = exo s.priority;
            queue_full = qf s.queue_full;
          }

  let transition t =
    node
      (fun (t : transition_expr) ->
        { actions = list leaf t.actions; target = qi t.target })
      t

  let def_choice (c : def_choice) : def_choice =
    {
      name = leaf c.name;
      guard = leaf c.guard;
      if_ = transition c.if_;
      else_ = transition c.else_;
    }

  let rec state_member : state_member -> state_member = function
    | Def_choice c -> Def_choice (def_choice c)
    | Def_state s -> Def_state (def_state s)
    | Entry a -> Entry (list leaf a)
    | Exit a -> Exit (list leaf a)
    | Initial t -> Initial (transition t)
    | Transition t ->
        Transition
          {
            signal = leaf t.signal;
            guard = opt leaf t.guard;
            action =
              (match t.action with
              | Transition t -> Transition (transition t)
              | Do a -> Do (list leaf a));
          }
    | Include s -> Include (str s)

  and def_state (s : def_state) : def_state =
    { name = leaf s.name; members = list (ann (node state_member)) s.members }

  let typed name ty' = (leaf name, opt ty ty')

  let state_machine_member : state_machine_member -> state_machine_member =
    function
    | Def_abs_type d -> Def_abs_type (abs_type d)
    | Def_action d ->
        let name, type_ = typed d.name d.type_ in
        Def_action { name; type_ }
    | Def_alias_type d -> Def_alias_type (alias_type d)
    | Def_array d -> Def_array (def_array d)
    | Def_choice c -> Def_choice (def_choice c)
    | Def_constant d -> Def_constant (def_constant d)
    | Def_enum d -> Def_enum (def_enum d)
    | Def_guard d ->
        let name, type_ = typed d.name d.type_ in
        Def_guard { name; type_ }
    | Def_signal d ->
        let name, type_ = typed d.name d.type_ in
        Def_signal { name; type_ }
    | Def_state s -> Def_state (def_state s)
    | Def_struct d -> Def_struct (def_struct d)
    | Initial t -> Initial (transition t)
    | Include s -> Include (str s)

  let def_state_machine (d : def_state_machine) : def_state_machine =
    {
      name = leaf d.name;
      members = opt (list (ann (node state_machine_member))) d.members;
    }

  let component_member : component_member -> component_member = function
    | Def_abs_type d -> Def_abs_type (abs_type d)
    | Def_alias_type d -> Def_alias_type (alias_type d)
    | Def_array d -> Def_array (def_array d)
    | Def_constant d -> Def_constant (def_constant d)
    | Def_enum d -> Def_enum (def_enum d)
    | Def_state_machine d -> Def_state_machine (def_state_machine d)
    | Def_struct d -> Def_struct (def_struct d)
    | Spec_command c ->
        Spec_command
          {
            c with
            name = leaf c.name;
            params = formal_params c.params;
            opcode = exo c.opcode;
            priority = exo c.priority;
            queue_full = qf c.queue_full;
          }
    | Spec_container c ->
        Spec_container
          {
            name = leaf c.name;
            id = exo c.id;
            default_priority = exo c.default_priority;
          }
    | Spec_event e ->
        Spec_event
          {
            e with
            name = leaf e.name;
            params = formal_params e.params;
            id = exo e.id;
            format = str e.format;
            throttle =
              opt
                (fun (t : event_throttle) : event_throttle ->
                  { count = ex t.count; every = exo t.every })
                e.throttle;
          }
    | Spec_internal_port p ->
        Spec_internal_port
          {
            name = leaf p.name;
            params = formal_params p.params;
            priority = exo p.priority;
            queue_full = qf p.queue_full;
          }
    | Spec_param p ->
        Spec_param
          {
            p with
            name = leaf p.name;
            type_ = ty p.type_;
            default = exo p.default;
            id = exo p.id;
            set_opcode = exo p.set_opcode;
            save_opcode = exo p.save_opcode;
          }
    | Spec_port_instance p -> Spec_port_instance (port_instance p)
    | Spec_port_matching m ->
        Spec_port_matching { port1 = leaf m.port1; port2 = leaf m.port2 }
    | Spec_record r ->
        Spec_record
          { r with name = leaf r.name; type_ = ty r.type_; id = exo r.id }
    | Spec_sm_instance i ->
        Spec_sm_instance
          {
            name = leaf i.name;
            machine = qi i.machine;
            priority = exo i.priority;
            queue_full = qf i.queue_full;
          }
    | Spec_tlm_channel t ->
        let limits = list (fun (k, e) -> (leaf k, ex e)) in
        Spec_tlm_channel
          {
            t with
            name = leaf t.name;
            type_ = ty t.type_;
            id = exo t.id;
            format = stro t.format;
            low = limits t.low;
            high = limits t.high;
          }
    | Spec_include s -> Spec_include (str s)
    | Spec_import_interface q -> Spec_import_interface (qi q)

  let def_component (c : def_component) =
    {
      c with
      name = leaf c.name;
      members = list (ann (node component_member)) c.members;
    }

  let def_component_instance (i : def_component_instance) :
      def_component_instance =
    {
      name = leaf i.name;
      component = qi i.component;
      base_id = ex i.base_id;
      impl_type = stro i.impl_type;
      file = stro i.file;
      queue_size = exo i.queue_size;
      stack_size = exo i.stack_size;
      priority = exo i.priority;
      cpu = exo i.cpu;
      init =
        list
          (ann
             (node (fun (s : spec_init) ->
                  { phase = ex s.phase; code = str s.code })))
          i.init;
    }

  let port_instance_id =
    node (fun (p : port_instance_id) : port_instance_id ->
        { component = qi p.component; port = leaf p.port })

  let connection (c : connection) =
    {
      c with
      from_port = port_instance_id c.from_port;
      from_index = exo c.from_index;
      to_port = port_instance_id c.to_port;
      to_index = exo c.to_index;
    }

  let tlm_packet_set_member : tlm_packet_set_member -> tlm_packet_set_member =
    function
    | Packet p ->
        Packet
          {
            name = leaf p.name;
            id = exo p.id;
            group = ex p.group;
            channels = list qi p.channels;
          }
    | Include s -> Include (str s)

  let topology_member : topology_member -> topology_member = function
    | Comp_instance c ->
        Comp_instance
          {
            instance = qi c.instance;
            params = list (fun (x, e) -> (leaf x, ex e)) c.params;
          }
    | Connection_graph (Direct g) ->
        Connection_graph
          (Direct
             {
               graph_name = leaf g.graph_name;
               graph_connections =
                 list (ann (node connection)) g.graph_connections;
             })
    | Connection_graph (Pattern p) ->
        Connection_graph
          (Pattern
             {
               p with
               pattern_source = qi p.pattern_source;
               pattern_targets = list qi p.pattern_targets;
             })
    | Include s -> Include (str s)
    | Port p -> Port { name = leaf p.name; port = port_instance_id p.port }
    | Tlm_packet_set s ->
        Tlm_packet_set
          {
            name = leaf s.name;
            members = list (ann (node tlm_packet_set_member)) s.members;
            omit = list qi s.omit;
          }
    | Top_import q -> Top_import (qi q)

  let topology_members ms = list (ann (node topology_member)) ms

  let def_topology (t : def_topology) =
    {
      t with
      name = leaf t.name;
      implements = List.map qi t.implements;
      members = topology_members t.members;
    }

  let interface_member : interface_member -> interface_member = function
    | Port_instance p -> Port_instance (port_instance p)
    | Import q -> Import (qi q)

  let def_interface (i : def_interface) : def_interface =
    {
      name = leaf i.name;
      members = list (ann (node interface_member)) i.members;
    }

  let template_param : template_param -> template_param = function
    | Constant_param p ->
        Constant_param { name = leaf p.name; type_ = ty p.type_ }
    | Instance_param p ->
        Instance_param { name = leaf p.name; interface = qi p.interface }
    | Type_param n -> Type_param (leaf n)

  let template_arg : template_arg -> template_arg = function
    | Constant_arg e -> Constant_arg (ex e)
    | Instance_arg q -> Instance_arg (qi q)
    | Type_arg t -> Type_arg (ty t)

  let rec module_member_data : module_member -> module_member = function
    | Def_abs_type d -> Def_abs_type (abs_type d)
    | Def_alias_type d -> Def_alias_type (alias_type d)
    | Def_array d -> Def_array (def_array d)
    | Def_component d -> Def_component (def_component d)
    | Def_component_instance d ->
        Def_component_instance (def_component_instance d)
    | Def_constant d -> Def_constant (def_constant d)
    | Def_enum d -> Def_enum (def_enum d)
    | Def_interface d -> Def_interface (def_interface d)
    | Def_module m ->
        Def_module
          { name = leaf m.name; members = list module_member m.members }
    | Def_module_template t ->
        Def_module_template
          {
            name = leaf t.name;
            params = list (ann (node template_param)) t.params;
            members = list module_member t.members;
          }
    | Def_port d -> Def_port (def_port d)
    | Def_state_machine d -> Def_state_machine (def_state_machine d)
    | Def_struct d -> Def_struct (def_struct d)
    | Def_system s ->
        Def_system { name = leaf s.name; topology = qi s.topology }
    | Def_topology d -> Def_topology (def_topology d)
    | Spec_include s -> Spec_include (str s)
    | Spec_loc l -> Spec_loc { l with name = qi l.name; path = str l.path }
    | Spec_template_expand e ->
        Spec_template_expand
          {
            template = qi e.template;
            args = list (node template_arg) e.args;
            members = opt (list module_member) e.members;
          }

  and module_member m = ann (node module_member_data) m

  let translation_unit tu = { tu_members = list module_member tu.tu_members }
end

include Map (struct
  let loc _ = dummy_loc
end)
