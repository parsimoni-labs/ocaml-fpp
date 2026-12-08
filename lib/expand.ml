(** Expansion of module templates.

    An expansion is replaced by the members of its template, or by its own
    member list, as if they were written where the expansion is. Their names are
    rewritten so that they resolve there as the spec resolves them inside the
    expansion: in the members of the expansion, then in the bound parameters,
    then where the template is defined. A name stays as written when it already
    resolves to the same definition where the members land, and becomes an
    absolute name otherwise. A constant parameter becomes its argument,
    converted to the type of the parameter as far as the argument is a literal;
    a type or instance parameter becomes its argument. *)

open Ast
module SMap = Map.Make (String)

(* {1 Scopes} *)

type group =
  | Value
  | Type
  | Port
  | Component
  | Instance
  | State_machine
  | Interface
  | Template

let all_groups =
  [ Value; Type; Port; Component; Instance; State_machine; Interface; Template ]

type def =
  | Alias of type_name node
  | Array_def of def_array
  | Struct_def of def_struct
  | Enum_def of def_enum
  | Template_def of def_module_template
  | Interface_def of def_interface
  | Component_def of def_component
  | Instance_def of def_component_instance
  | Topology_def of def_topology
  | Other

type entry = { groups : group list; def : def; loc : loc }

(* The definitions of a scope, by name, and its nested scopes. *)
type scope = { names : entry list SMap.t; subs : scope SMap.t }

let empty = { names = SMap.empty; subs = SMap.empty }

let rec merge a b =
  {
    names = SMap.union (fun _ x y -> Some (x @ y)) a.names b.names;
    subs = SMap.union (fun _ x y -> Some (merge x y)) a.subs b.subs;
  }

let add (id : ident node) groups def s =
  let prev = Option.value ~default:[] (SMap.find_opt id.data s.names) in
  let e = { groups; def; loc = id.loc } in
  { s with names = SMap.add id.data (e :: prev) s.names }

let add_sub (id : ident node) sub s =
  let sub =
    match SMap.find_opt id.data s.subs with
    | None -> sub
    | Some prev -> merge prev sub
  in
  { s with subs = SMap.add id.data sub s.subs }

let add_enum (e : def_enum) s =
  let constants =
    List.fold_left
      (fun s (_, (c : def_enum_constant node), _) ->
        add c.data.name [ Value ] Other s)
      empty e.constants
  in
  add e.name [ Type; Value ] (Enum_def e) s |> add_sub e.name constants

(* The type and constant definitions that modules, components and state
   machines share. *)
let add_type_def (m : module_member) s =
  match m with
  | Def_abs_type t -> add t.name [ Type ] Other s
  | Def_alias_type t -> add t.name [ Type ] (Alias t.type_) s
  | Def_array a -> add a.name [ Type ] (Array_def a) s
  | Def_struct t -> add t.name [ Type ] (Struct_def t) s
  | Def_enum e -> add_enum e s
  | Def_constant c -> add c.name [ Value ] Other s
  | _ -> s

let sm_scope (sm : def_state_machine) =
  let state = { sm.name with data = "State" } in
  List.fold_left
    (fun s (_, (m : state_machine_member node), _) ->
      match m.data with
      | Def_abs_type t -> add_type_def (Def_abs_type t) s
      | Def_alias_type t -> add_type_def (Def_alias_type t) s
      | Def_array a -> add_type_def (Def_array a) s
      | Def_struct t -> add_type_def (Def_struct t) s
      | Def_enum e -> add_type_def (Def_enum e) s
      | Def_constant c -> add_type_def (Def_constant c) s
      | _ -> s)
    (add state [ Type; Value ] Other empty)
    (Option.value ~default:[] sm.members)

let add_sm (sm : def_state_machine) s =
  add sm.name [ State_machine; Value; Type ] Other s
  |> add_sub sm.name (sm_scope sm)

let component_scope (c : def_component) =
  List.fold_left
    (fun s (_, (m : component_member node), _) ->
      match m.data with
      | Def_abs_type t -> add_type_def (Def_abs_type t) s
      | Def_alias_type t -> add_type_def (Def_alias_type t) s
      | Def_array a -> add_type_def (Def_array a) s
      | Def_struct t -> add_type_def (Def_struct t) s
      | Def_enum e -> add_type_def (Def_enum e) s
      | Def_constant c -> add_type_def (Def_constant c) s
      | Def_state_machine sm -> add_sm sm s
      | _ -> s)
    empty c.members

let rec module_scope members =
  List.fold_left
    (fun s (_, (m : module_member node), _) ->
      match m.data with
      | Def_port p -> add p.name [ Port ] Other s
      | Def_component c ->
          add c.name
            [ Component; Value; Type; State_machine ]
            (Component_def c) s
          |> add_sub c.name (component_scope c)
      | Def_component_instance i -> add i.name [ Instance ] (Instance_def i) s
      | Def_topology t -> add t.name [ Instance ] (Topology_def t) s
      | Def_state_machine sm -> add_sm sm s
      | Def_interface i -> add i.name [ Interface ] (Interface_def i) s
      | Def_module d ->
          add d.name all_groups Other s
          |> add_sub d.name (module_scope d.members)
      | Def_module_template t -> add t.name [ Template ] (Template_def t) s
      | d -> add_type_def d s)
    empty members

let rec scope_at s = function
  | [] -> Some s
  | x :: rest -> Option.bind (SMap.find_opt x s.subs) (fun s -> scope_at s rest)

let entry s g name =
  Option.bind
    (SMap.find_opt name s.names)
    (List.find_opt (fun e -> List.mem g e.groups))

(* The prefixes of [path], longest first. *)
let prefixes path =
  let n = List.length path in
  List.init (n + 1) (fun k -> List.filteri (fun i _ -> i < n - k) path)

(* The scope around [path] that defines [name] in [g], innermost first, with
   the definition. *)
let resolve root path g name =
  List.find_map
    (fun p ->
      Option.bind (scope_at root p) (fun s ->
          Option.map (fun e -> (p, e)) (entry s g name)))
    (prefixes path)

(* The full name of the definition that [q] names at [path], with the
   definition. *)
let rec resolve_qi root path g = function
  | Unqualified id ->
      Option.map
        (fun (p, e) -> (p @ [ id.data ], e))
        (resolve root path g id.data)
  | Absolute id -> Option.map (fun e -> ([ id.data ], e)) (entry root g id.data)
  | Qualified (q, id) ->
      Option.bind (resolve_qi root path g q.data) (fun (p, _) ->
          Option.bind (scope_at root p) (fun s ->
              Option.map (fun e -> (p @ [ id.data ], e)) (entry s g id.data)))

let parent path = List.filteri (fun i _ -> i < List.length path - 1) path

(* {1 Renaming} *)

(* What the first identifier of a use becomes. A bound parameter becomes its
   argument: an expression, a type name or a qualified identifier. *)
type action =
  | Keep
  | Path of string list
  | Expr of expr node
  | Type_name of type_name node
  | Qual of qual_ident node

(* A renamer: the action on the first identifier of a use, at a path inside the
   members being renamed. *)
type renamer = string list -> group -> ident node -> action

let abs_qi loc = function
  | [] -> invalid_arg "Expand.abs_qi"
  | x :: rest ->
      List.fold_left
        (fun q y -> Qualified (node loc q, node loc y))
        (Absolute (node loc x))
        rest

let abs_expr loc = function
  | [] -> invalid_arg "Expand.abs_expr"
  | x :: rest ->
      List.fold_left
        (fun e y -> Dot (node loc e, node loc y))
        (Absolute_ident (node loc x))
        rest

let rec qi (r : renamer) inner g (q : qual_ident node) =
  let data =
    match q.data with
    | Unqualified id -> (
        match r inner g id with
        | Path p -> abs_qi id.loc p
        | Qual q -> q.data
        | Keep | Expr _ | Type_name _ -> q.data)
    | Absolute _ -> q.data
    | Qualified (q', id) -> Qualified (qi r inner g q', id)
  in
  { q with data }

let rec expr (r : renamer) inner (e : expr node) =
  let ex = expr r inner in
  let data =
    match e.data with
    | Ident id -> (
        match r inner Value id with
        | Path p -> abs_expr id.loc p
        | Expr a -> a.data
        | Keep | Type_name _ | Qual _ -> e.data)
    | Absolute_ident _ | Literal _ -> e.data
    | Array es -> Array (List.map ex es)
    | Binop (a, op, b) -> Binop (ex a, op, ex b)
    | Dot (a, x) -> Dot (ex a, x)
    | Paren a -> Paren (ex a)
    | Sizeof t -> Sizeof (type_name r inner t)
    | Struct ms ->
        Struct
          (List.map
             (fun (m : struct_member node) ->
               { m with data = { m.data with value = ex m.data.value } })
             ms)
    | Subscript (a, i) -> Subscript (ex a, ex i)
    | Unop (op, a) -> Unop (op, ex a)
  in
  { e with data }

and type_name r inner (t : type_name node) =
  match t.data with
  | Bool | Float _ | Int _ -> t
  | String e -> { t with data = String (Option.map (expr r inner) e) }
  | Qual ({ data = Unqualified id; _ } as q) -> (
      match r inner Type id with
      | Type_name a -> a
      | Path p -> { t with data = Qual { q with data = abs_qi id.loc p } }
      | Keep | Expr _ | Qual _ -> t)
  | Qual q -> { t with data = Qual (qi r inner Type q) }

let opt = Option.map
let annotated f (pre, x, post) = (pre, f x, post)
let map_node f (n : _ node) = { n with data = f n.data }

let formal_params r inner ps =
  List.map
    (annotated
       (map_node (fun (p : formal_param) ->
            { p with type_ = type_name r inner p.type_ })))
    ps

let def_array r inner (a : def_array) =
  {
    a with
    size = expr r inner a.size;
    elt_type = type_name r inner a.elt_type;
    default = opt (expr r inner) a.default;
  }

let def_struct r inner (s : def_struct) =
  let member (m : struct_type_member) =
    {
      m with
      type_ = type_name r inner m.type_;
      size = opt (expr r inner) m.size;
    }
  in
  {
    s with
    members = List.map (annotated (map_node member)) s.members;
    default = opt (expr r inner) s.default;
  }

let def_enum r inner (e : def_enum) =
  let inside = inner @ [ e.name.data ] in
  let constant (c : def_enum_constant) =
    { c with value = opt (expr r inside) c.value }
  in
  {
    e with
    type_ = opt (type_name r inner) e.type_;
    constants = List.map (annotated (map_node constant)) e.constants;
    default = opt (expr r inside) e.default;
  }

let def_state_machine r inner (sm : def_state_machine) =
  let inner = inner @ [ sm.name.data ] in
  let ty = opt (type_name r inner) in
  let member : state_machine_member -> state_machine_member = function
    | Def_alias_type t ->
        Def_alias_type { t with type_ = type_name r inner t.type_ }
    | Def_array a -> Def_array (def_array r inner a)
    | Def_constant c -> Def_constant { c with value = expr r inner c.value }
    | Def_enum e -> Def_enum (def_enum r inner e)
    | Def_struct s -> Def_struct (def_struct r inner s)
    | Def_action a -> Def_action { a with type_ = ty a.type_ }
    | Def_guard g -> Def_guard { g with type_ = ty g.type_ }
    | Def_signal s -> Def_signal { s with type_ = ty s.type_ }
    | (Def_abs_type _ | Def_choice _ | Def_state _ | Initial _ | Include _) as m
      ->
        m
  in
  { sm with members = opt (List.map (annotated (map_node member))) sm.members }

let port_instance r inner : spec_port_instance -> spec_port_instance = function
  | General g ->
      General
        {
          g with
          size = opt (expr r inner) g.size;
          port = opt (qi r inner Port) g.port;
          priority = opt (expr r inner) g.priority;
        }
  | Special s -> Special { s with priority = opt (expr r inner) s.priority }

let spec_event r inner (e : spec_event) =
  let exo = opt (expr r inner) in
  let throttle (t : event_throttle) =
    { count = expr r inner t.count; every = exo t.every }
  in
  {
    e with
    params = formal_params r inner e.params;
    id = exo e.id;
    throttle = opt throttle e.throttle;
  }

let spec_param r inner (p : spec_param) =
  let exo = opt (expr r inner) in
  {
    p with
    type_ = type_name r inner p.type_;
    default = exo p.default;
    id = exo p.id;
    set_opcode = exo p.set_opcode;
    save_opcode = exo p.save_opcode;
  }

let spec_tlm_channel r inner (t : spec_tlm_channel) =
  let limit (k, e) = (k, expr r inner e) in
  {
    t with
    type_ = type_name r inner t.type_;
    id = opt (expr r inner) t.id;
    low = List.map limit t.low;
    high = List.map limit t.high;
  }

let component_member r inner : component_member -> component_member =
  let ex = expr r inner and exo = opt (expr r inner) in
  let ty = type_name r inner and params = formal_params r inner in
  function
  | Def_alias_type t -> Def_alias_type { t with type_ = ty t.type_ }
  | Def_array a -> Def_array (def_array r inner a)
  | Def_constant k -> Def_constant { k with value = ex k.value }
  | Def_enum e -> Def_enum (def_enum r inner e)
  | Def_state_machine sm -> Def_state_machine (def_state_machine r inner sm)
  | Def_struct s -> Def_struct (def_struct r inner s)
  | Spec_command k ->
      Spec_command
        {
          k with
          params = params k.params;
          opcode = exo k.opcode;
          priority = exo k.priority;
        }
  | Spec_container k ->
      Spec_container
        { k with id = exo k.id; default_priority = exo k.default_priority }
  | Spec_event e -> Spec_event (spec_event r inner e)
  | Spec_internal_port p ->
      Spec_internal_port
        { p with params = params p.params; priority = exo p.priority }
  | Spec_param p -> Spec_param (spec_param r inner p)
  | Spec_port_instance p -> Spec_port_instance (port_instance r inner p)
  | Spec_record k -> Spec_record { k with type_ = ty k.type_; id = exo k.id }
  | Spec_sm_instance s ->
      Spec_sm_instance
        {
          s with
          machine = qi r inner State_machine s.machine;
          priority = exo s.priority;
        }
  | Spec_tlm_channel t -> Spec_tlm_channel (spec_tlm_channel r inner t)
  | Spec_import_interface q -> Spec_import_interface (qi r inner Interface q)
  | (Def_abs_type _ | Spec_port_matching _ | Spec_include _) as m -> m

let def_component r inner (c : def_component) =
  let inner = inner @ [ c.name.data ] in
  let member = component_member r inner in
  { c with members = List.map (annotated (map_node member)) c.members }

let def_component_instance r inner (i : def_component_instance) =
  let exo = opt (expr r inner) in
  let init (s : spec_init) = { s with phase = expr r inner s.phase } in
  {
    i with
    component = qi r inner Component i.component;
    base_id = expr r inner i.base_id;
    queue_size = exo i.queue_size;
    stack_size = exo i.stack_size;
    priority = exo i.priority;
    cpu = exo i.cpu;
    init = List.map (annotated (map_node init)) i.init;
  }

let port_instance_id r inner (p : port_instance_id node) =
  map_node
    (fun (p : port_instance_id) ->
      { p with component = qi r inner Instance p.component })
    p

let connection r inner (c : connection) =
  let exo = opt (expr r inner) in
  {
    c with
    from_port = port_instance_id r inner c.from_port;
    from_index = exo c.from_index;
    to_port = port_instance_id r inner c.to_port;
    to_index = exo c.to_index;
  }

let tlm_packet_set r inner (s : spec_tlm_packet_set) =
  let inst = qi r inner Instance in
  let member : tlm_packet_set_member -> tlm_packet_set_member = function
    | Packet p ->
        Packet
          {
            p with
            id = opt (expr r inner) p.id;
            group = expr r inner p.group;
            channels = List.map inst p.channels;
          }
    | Include _ as m -> m
  in
  {
    s with
    members = List.map (annotated (map_node member)) s.members;
    omit = List.map inst s.omit;
  }

let topology_member r inner : topology_member -> topology_member =
  let inst = qi r inner Instance in
  function
  | Comp_instance c ->
      Comp_instance
        {
          instance = inst c.instance;
          params = List.map (fun (x, e) -> (x, expr r inner e)) c.params;
        }
  | Connection_graph (Direct d) ->
      let connections =
        List.map (annotated (map_node (connection r inner))) d.graph_connections
      in
      Connection_graph (Direct { d with graph_connections = connections })
  | Connection_graph (Pattern p) ->
      Connection_graph
        (Pattern
           {
             p with
             pattern_source = inst p.pattern_source;
             pattern_targets = List.map inst p.pattern_targets;
           })
  | Port p -> Port { p with port = port_instance_id r inner p.port }
  | Tlm_packet_set s -> Tlm_packet_set (tlm_packet_set r inner s)
  | Top_import q -> Top_import (inst q)
  | Include _ as m -> m

let def_topology r inner (t : def_topology) =
  (* Two instance parameters bound to one instance name it once. *)
  let seen = Hashtbl.create 8 in
  let instance_name (m : topology_member node) =
    match m.data with
    | Comp_instance c -> Some (string_of_qual_ident c.instance.data)
    | _ -> None
  in
  let rename ((_, m, _) as ann) =
    let ((_, m', _) as renamed) =
      annotated (map_node (topology_member r inner)) ann
    in
    match (instance_name m, instance_name m') with
    | Some before, Some after ->
        if before <> after && Hashtbl.mem seen after then None
        else (
          Hashtbl.replace seen after ();
          Some renamed)
    | _ -> Some renamed
  in
  {
    t with
    implements = List.map (qi r inner Interface) t.implements;
    members = List.filter_map rename t.members;
  }

let def_interface r inner (i : def_interface) =
  let member : interface_member -> interface_member = function
    | Port_instance p -> Port_instance (port_instance r inner p)
    | Import q -> Import (qi r inner Interface q)
  in
  { i with members = List.map (annotated (map_node member)) i.members }

let rec module_member r inner (m : module_member) : module_member =
  match m with
  | Def_alias_type t ->
      Def_alias_type { t with type_ = type_name r inner t.type_ }
  | Def_array a -> Def_array (def_array r inner a)
  | Def_component c -> Def_component (def_component r inner c)
  | Def_component_instance i ->
      Def_component_instance (def_component_instance r inner i)
  | Def_constant c -> Def_constant { c with value = expr r inner c.value }
  | Def_enum e -> Def_enum (def_enum r inner e)
  | Def_interface i -> Def_interface (def_interface r inner i)
  | Def_module d ->
      Def_module
        { d with members = members r (inner @ [ d.name.data ]) d.members }
  | Def_port p ->
      Def_port
        {
          p with
          params = formal_params r inner p.params;
          return = opt (type_name r inner) p.return;
        }
  | Def_state_machine sm -> Def_state_machine (def_state_machine r inner sm)
  | Def_struct s -> Def_struct (def_struct r inner s)
  | Def_system s ->
      Def_system { s with topology = qi r inner Instance s.topology }
  | Def_topology t -> Def_topology (def_topology r inner t)
  | ( Def_abs_type _ | Def_module_template _ | Spec_include _ | Spec_loc _
    | Spec_template_expand _ ) as m ->
      m

and members r inner ms =
  List.map (annotated (map_node (module_member r inner))) ms

(* {1 Expansions} *)

type expansion = {
  at : string list;  (** The module of the expansion. *)
  def_at : string list;  (** The module of the template. *)
  params : (group * string * action) list;
  body : module_member node annotated list;
}

(* The action that puts the definition [target] of [id] at [site], where [full]
   resolves [id] to [plain]. *)
let place ~plain (id : ident node) = function
  | Some p -> if plain = Some p then Keep else Path (p @ [ id.data ])
  | None -> if plain = None then Keep else Path [ id.data ]

let plain full x inner g (id : ident node) =
  Option.map fst (resolve full (x.at @ inner) g id.data)

(* The names of an argument resolve where the template is expanded. *)
let argument full x : renamer =
 fun inner g id ->
  place ~plain:(plain full x inner g id) id
    (Option.map fst (resolve full x.at g id.data))

let body full x : renamer =
  let local = module_scope x.body in
  let arg = argument full x in
  fun inner g id ->
    match resolve local inner g id.data with
    | Some (p, _) -> place ~plain:(plain full x inner g id) id (Some (x.at @ p))
    | None -> (
        match
          List.find_opt (fun (g', n, _) -> g = g' && n = id.data) x.params
        with
        | Some (_, _, Expr e) -> Expr (expr arg inner e)
        | Some (_, _, Type_name t) -> Type_name (type_name arg inner t)
        | Some (_, _, Qual q) -> Qual (qi arg inner Instance q)
        | Some (_, _, ((Keep | Path _) as a)) -> a
        | None ->
            place ~plain:(plain full x inner g id) id
              (Option.map fst (resolve full x.def_at g id.data)))

(* {2 Conversion of constant arguments} *)

(* The renamer that makes each name absolute, resolved at [path]. *)
let absolutely full path : renamer =
 fun _ g id ->
  match resolve full path g id.data with
  | Some (p, _) -> Path (p @ [ id.data ])
  | None -> Keep

let absolute full path e = expr (absolutely full path) [] e

let int_literal (e : expr node) =
  match e.data with Literal (Int s) -> int_of_string_opt s | _ -> None

(* The definition that [t] names at [path], aliases followed, with the module
   that holds it. *)
let rec named_type full path (t : type_name node) =
  match t.data with
  | Qual q -> (
      match resolve_qi full path Type q.data with
      | Some (p, { def = Alias t; _ }) -> named_type full (parent p) t
      | Some (p, e) -> Some (parent p, e.def)
      | None -> None)
  | Bool | Float _ | Int _ | String _ -> None

let rec default_value full path (t : type_name node) =
  let lit l = Some (node t.loc (Literal l)) in
  match t.data with
  | Int _ -> lit (Int "0")
  | Float _ -> lit (Float "0.0")
  | Bool -> lit (Bool false)
  | String _ -> lit (String "")
  | Qual _ -> (
      match named_type full path t with
      | Some (p, Struct_def s) -> (
          match s.default with
          | Some d -> Some (convert full p t (absolute full p d))
          | None -> Some (convert full p t (node t.loc (Struct []))))
      | Some (p, Array_def a) -> (
          match a.default with
          | Some d -> Some (convert full p t (absolute full p d))
          | None ->
              Option.map
                (fun v -> replicate full p a v)
                (default_value full p a.elt_type))
      | Some (p, Enum_def e) -> (
          let inside = p @ [ e.name.data ] in
          match (e.default, e.constants) with
          | Some d, _ -> Some (absolute full inside d)
          | None, (_, c, _) :: _ ->
              Some (node t.loc (abs_expr t.loc (inside @ [ c.data.name.data ])))
          | None, [] -> None)
      | Some _ | None -> None)

and replicate full path (a : def_array) (v : expr node) =
  match int_literal a.size with
  | Some n -> node v.loc (Array (List.init n (fun _ -> v)))
  | None -> convert full path a.elt_type v

(* [e] converted to [t]: a struct literal gets the members that it omits, with
   the default value of their type, and a scalar stands for an array of
   copies. *)
and convert full path (t : type_name node) (e : expr node) =
  match (named_type full path t, e.data) with
  | Some (p, Struct_def s), Struct given ->
      let find name =
        List.find_opt
          (fun (m : struct_member node) -> m.data.name.data = name)
          given
      in
      let member (_, (m : struct_type_member node), _) =
        let m = m.data in
        let sized ~default v =
          match (Option.bind m.size int_literal, v.data) with
          | Some n, Literal _ -> node v.loc (Array (List.init n (fun _ -> v)))
          | Some n, _ when default ->
              node v.loc (Array (List.init n (fun _ -> v)))
          | _ -> v
        in
        match find m.name.data with
        | Some g ->
            Some
              {
                g with
                data =
                  {
                    g.data with
                    value =
                      sized ~default:false (convert full p m.type_ g.data.value);
                  };
              }
        | None ->
            Option.map
              (fun v ->
                node e.loc
                  ({ name = m.name; value = sized ~default:true v }
                    : struct_member))
              (default_value full p m.type_)
      in
      let known (g : struct_member node) =
        List.exists
          (fun (_, (m : struct_type_member node), _) ->
            m.data.name.data = g.data.name.data)
          s.members
      in
      let extra = List.filter (fun g -> not (known g)) given in
      { e with data = Struct (List.filter_map member s.members @ extra) }
  | Some (p, Array_def a), Array es ->
      { e with data = Array (List.map (convert full p a.elt_type) es) }
  | Some (p, Array_def a), Literal _ ->
      replicate full p a (convert full p a.elt_type e)
  | _ -> e

(* {2 Binding} *)

let scope_name path = String.concat "." ("<tu>" :: path)

let param_kind : template_param -> _ = function
  | Constant_param p -> ("constant", p.name)
  | Instance_param p -> ("instance", p.name)
  | Type_param n -> ("type", n)

let arg_kind : template_arg -> _ = function
  | Constant_arg _ -> "constant"
  | Instance_arg _ -> "instance"
  | Type_arg _ -> "type"

let binding full ~def_at (p : template_param node) (a : template_arg node) =
  match (p.data, a.data) with
  | Constant_param p, Constant_arg e ->
      Some (Value, p.name.data, Expr (convert full def_at p.type_ e))
  | Type_param n, Type_arg t -> Some (Type, n.data, Type_name t)
  | Instance_param p, Instance_arg q -> Some (Instance, p.name.data, Qual q)
  | _ -> None

(* The errors of the arguments [args] of an expansion at [loc] of [t]. *)
let check_args ~scope loc (t : def_module_template) args =
  let n = List.length t.params and m = List.length args in
  if n <> m then
    [
      Check_env.errorf ~sm_name:scope loc
        "expected %d template argument%s, got %d" n
        (if n = 1 then "" else "s")
        m;
    ]
  else
    List.concat
      (List.map2
         (fun (_, (p : template_param node), _) (a : template_arg node) ->
           let kind, name = param_kind p.data in
           if kind = arg_kind a.data then []
           else
             [
               Check_env.errorf ~sm_name:scope a.loc
                 "invalid argument for template parameter '%s': expected a %s \
                  argument, got a %s argument"
                 name.data kind (arg_kind a.data);
             ])
         t.params args)

(* {2 Checks} *)

let errorf = Check_env.errorf

(* The errors of the members [ms] that may not appear in a template, or in the
   member list of an expansion. *)
let rec forbidden ~scope context ms =
  List.concat_map
    (fun (_, (m : module_member node), _) ->
      let err fmt =
        Fmt.kstr (fun msg -> [ errorf ~sm_name:scope m.loc "%s" msg ]) fmt
      in
      let inside =
        match context with
        | `Template -> "a module template"
        | `Expansion -> "a module template expansion"
      in
      match (m.data, context) with
      | Def_module d, _ -> forbidden ~scope context d.members
      | Def_module_template _, `Template ->
          err "module template definitions cannot be nested"
      | Def_module_template _, `Expansion ->
          err
            "module template definitions cannot appear inside a template \
             expansion"
      | Spec_template_expand _, `Template ->
          err "template expansion specifiers cannot appear inside %s" inside
      | Spec_template_expand _, `Expansion ->
          err "template expansions cannot be nested"
      | Def_system _, _ ->
          err "system definitions cannot appear inside %s" inside
      | Def_topology { deployment = true; _ }, _ ->
          err "deployment topology cannot appear inside %s" inside
      | _ -> [])
    ms

(* The errors of the parameters of [t], defined in the module [at]. *)
let check_params full ~scope ~at (t : def_module_template) =
  let undefined what (q : qual_ident node) =
    [
      errorf ~sm_name:scope q.loc "undefined %s '%s'" what
        (string_of_qual_ident q.data);
    ]
  in
  List.concat_map
    (fun (_, (p : template_param node), _) ->
      match p.data with
      | Constant_param { type_ = { data = Qual q; _ }; _ } -> (
          match resolve_qi full at Type q.data with
          | Some _ -> []
          | None -> undefined "type" q)
      | Instance_param { interface = q; _ } -> (
          match resolve_qi full at Interface q.data with
          | Some (_, { def = Interface_def _; _ }) -> []
          | _ -> undefined "interface" q)
      | Constant_param _ | Type_param _ -> [])
    t.params

let rec templates path ms =
  List.concat_map
    (fun (_, (m : module_member node), _) ->
      match m.data with
      | Def_module d -> templates (path @ [ d.name.data ]) d.members
      | Def_module_template t -> [ (path, t) ]
      | _ -> [])
    ms

let check_template full (at, (t : def_module_template)) =
  let scope = scope_name at in
  forbidden ~scope `Template t.members @ check_params full ~scope ~at t

(* {3 Ports of interface instances} *)

(* What an interface requires of a port: its kind, port type and size. *)
type shape =
  | General_port of general_port_kind * string list option * int option
  | Special_port of special_port_kind * special_input_kind option

type port = { name : string; shape : shape }

let port_of full path : spec_port_instance -> port = function
  | General g ->
      let port_type (q : qual_ident node) =
        match resolve_qi full path Port q.data with
        | Some (p, _) -> p
        | None -> List.map unnode (list_of_qual_ident q.data)
      in
      let size = match g.size with None -> Some 1 | Some e -> int_literal e in
      {
        name = g.name.data;
        shape = General_port (g.kind, Option.map port_type g.port, size);
      }
  | Special s ->
      { name = s.name.data; shape = Special_port (s.kind, s.input_kind) }

let rec interface_ports full ~seen path (i : def_interface) =
  List.concat_map
    (fun (_, (m : interface_member node), _) ->
      match m.data with
      | Port_instance p -> [ port_of full path p ]
      | Import q -> imported_ports full ~seen path q)
    i.members

and imported_ports full ~seen path (q : qual_ident node) =
  match resolve_qi full path Interface q.data with
  | Some (p, { def = Interface_def j; _ }) when not (List.mem p seen) ->
      interface_ports full ~seen:(p :: seen) (parent p) j
  | _ -> []

let component_ports full path (c : def_component) =
  List.concat_map
    (fun (_, (m : component_member node), _) ->
      match m.data with
      | Spec_port_instance p -> [ port_of full path p ]
      | Spec_import_interface q -> imported_ports full ~seen:[] path q
      | _ -> [])
    c.members

(* The ports of the component instance or topology [p], with its definition
   [e]. *)
let rec instance_ports full ~seen (p, (e : entry)) =
  let at = parent p in
  match e.def with
  | Instance_def i -> (
      match resolve_qi full at Component i.component.data with
      | Some (cp, { def = Component_def c; _ }) ->
          Some (component_ports full cp c)
      | _ -> None)
  | Topology_def t when not (List.mem p seen) ->
      let port (_, (m : topology_member node), _) =
        match m.data with
        | Port tp ->
            let pid = tp.port.data in
            Option.bind (resolve_qi full at Instance pid.component.data)
              (fun r ->
                Option.bind
                  (instance_ports full ~seen:(p :: seen) r)
                  (fun ps ->
                    List.find_opt (fun (q : port) -> q.name = pid.port.data) ps))
            |> Option.map (fun q -> { q with name = tp.name.data })
        | _ -> None
      in
      Some (List.filter_map port t.members)
  | _ -> None

(* The errors of the argument [arg] of the instance parameter [name] of
   interface [iface]. *)
let check_instance_arg full ~scope ~at ~def_at name (iface : qual_ident node)
    (arg : qual_ident node) =
  match
    ( resolve_qi full def_at Interface iface.data,
      Option.bind
        (resolve_qi full at Instance arg.data)
        (instance_ports full ~seen:[]) )
  with
  | Some (ip, { def = Interface_def i; _ }), Some have ->
      let problem (want : port) =
        match List.find_opt (fun (h : port) -> h.name = want.name) have with
        | None -> Some "is missing"
        | Some h when h.shape <> want.shape ->
            Some "does not match its definition in the interface"
        | Some _ -> None
      in
      List.filter_map
        (fun (want : port) ->
          Option.map
            (fun problem ->
              errorf ~sm_name:scope arg.loc
                "'%s' does not implement interface '%s' of template parameter \
                 '%s': port '%s' %s"
                (string_of_qual_ident arg.data)
                (string_of_qual_ident iface.data)
                name want.name problem)
            (problem want))
        (interface_ports full ~seen:[ ip ] (parent ip) i)
  | _ -> []

(* The errors of the ports that the members [ms] of an expansion use through
   an instance parameter, which must be ports of its interface. *)
let rec check_param_ports ~scope local params inner ms =
  let endpoint (pid : port_instance_id node) =
    match pid.data.component.data with
    | Unqualified id when Option.is_none (resolve local inner Instance id.data)
      -> (
        match List.assoc_opt id.data params with
        | Some ((iface : qual_ident node), ports)
          when not
                 (List.exists
                    (fun (p : port) -> p.name = pid.data.port.data)
                    ports) ->
            [
              errorf ~sm_name:scope pid.loc
                "'%s' is not a port instance of interface '%s'"
                pid.data.port.data
                (string_of_qual_ident iface.data);
            ]
        | _ -> [])
    | _ -> []
  in
  let topology_member (_, (m : topology_member node), _) =
    match m.data with
    | Connection_graph (Direct d) ->
        List.concat_map
          (fun (_, (c : connection node), _) ->
            endpoint c.data.from_port @ endpoint c.data.to_port)
          d.graph_connections
    | Port p -> endpoint p.port
    | _ -> []
  in
  List.concat_map
    (fun (_, (m : module_member node), _) ->
      match m.data with
      | Def_module d ->
          check_param_ports ~scope local params (inner @ [ d.name.data ])
            d.members
      | Def_topology t -> List.concat_map topology_member t.members
      | _ -> [])
    ms

let param_group : template_param -> group = function
  | Constant_param _ -> Value
  | Instance_param _ -> Instance
  | Type_param _ -> Type

(* The errors of parameters that share a name in a name group, or with a
   definition of the members of the expansion. *)
let check_param_names ~scope local pairs =
  let rec go seen = function
    | [] -> []
    | ((p : template_param node), (a : template_arg node)) :: rest ->
        let g = param_group p.data and _, name = param_kind p.data in
        let duplicate =
          match List.assoc_opt (g, name.data) seen with
          | Some (first : loc) ->
              [
                errorf ~sm_name:scope a.loc
                  "duplicate template parameter '%s' (first bound at %s:%d:%d)"
                  name.data first.file first.line first.col;
              ]
          | None -> []
        in
        let conflict =
          match entry local g name.data with
          | Some e ->
              [
                errorf ~sm_name:scope p.loc
                  "template parameter '%s' conflicts with a definition in the \
                   template body (at %s:%d:%d)"
                  name.data e.loc.file e.loc.line e.loc.col;
              ]
          | None -> []
        in
        duplicate @ conflict @ go (((g, name.data), a.loc) :: seen) rest
  in
  go [] pairs

(* {2 Walks} *)

(* [members] with each expansion at the path [path] replaced by [f path node
   expansion]. Template definitions are kept as they are. *)
let rec walk f path ms =
  List.concat_map
    (fun ((pre, (m : module_member node), post) as member) ->
      match m.data with
      | Def_module d ->
          let members = walk f (path @ [ d.name.data ]) d.members in
          [ (pre, { m with data = Def_module { d with members } }, post) ]
      | Spec_template_expand e -> f path m e
      | _ -> [ member ])
    ms

type pending = {
  site : string list;
  template_at : string list;
  pairs : (template_param node * template_arg node) list;
  members : module_member node annotated list;
}

type argument = {
  scope : string;
  name : string;
  type_ : type_name node;
  value : expr node;
}

(* The checks of an expansion [p] once the model [full] is known, and the
   constant arguments that must convert to the types of their parameters. *)
let check_expansion full p =
  let scope = scope_name p.site in
  let local = module_scope p.members in
  let instance_params =
    List.filter_map
      (fun ((param : template_param node), (a : template_arg node)) ->
        match (param.data, a.data) with
        | Instance_param { name; interface }, Instance_arg _ ->
            let ports =
              match resolve_qi full p.template_at Interface interface.data with
              | Some (ip, { def = Interface_def i; _ }) ->
                  interface_ports full ~seen:[ ip ] (parent ip) i
              | _ -> []
            in
            Some (name.data, (interface, ports))
        | _ -> None)
      p.pairs
  in
  let args =
    List.concat_map
      (fun ((param : template_param node), (a : template_arg node)) ->
        match (param.data, a.data) with
        | Instance_param { name; interface }, Instance_arg q ->
            check_instance_arg full ~scope ~at:p.site ~def_at:p.template_at
              name.data interface q
        | _ -> [])
      p.pairs
  in
  let arguments =
    List.filter_map
      (fun ((param : template_param node), (a : template_arg node)) ->
        match (param.data, a.data) with
        | Constant_param { name; type_ }, Constant_arg e ->
            Some
              {
                scope;
                name = name.data;
                type_ = type_name (absolutely full p.template_at) [] type_;
                value = absolute full p.site e;
              }
        | _ -> None)
      p.pairs
  in
  ( check_param_names ~scope local p.pairs
    @ args
    @ check_param_ports ~scope local instance_params [] p.members,
    arguments )

(* The members that the expansion [e] at [path] stands for, before renaming;
   [queue] records what to rename them with, and [report] its errors. *)
let splice source queue report path (m : module_member node)
    (e : spec_template_expand) =
  let scope = scope_name path in
  Option.iter (fun ms -> report (forbidden ~scope `Expansion ms)) e.members;
  match resolve_qi source path Template e.template.data with
  | Some (p, { def = Template_def t; _ }) -> (
      match check_args ~scope m.loc t e.args with
      | [] ->
          let members = Option.value ~default:t.members e.members in
          Queue.add
            (Some
               {
                 site = path;
                 template_at = parent p;
                 pairs = List.map2 (fun (_, p, _) a -> (p, a)) t.params e.args;
                 members;
               })
            queue;
          members
      | ds ->
          Queue.add None queue;
          report ds;
          [])
  | _ ->
      Queue.add None queue;
      report
        [
          errorf ~sm_name:scope e.template.loc "undefined template '%s'"
            (string_of_qual_ident e.template.data);
        ];
      []

let run (tu : translation_unit) =
  let source = module_scope tu.tu_members in
  let pending = Queue.create () and diags = ref [] in
  let report ds = diags := List.rev_append ds !diags in
  let spliced = walk (splice source pending report) [] tu.tu_members in
  let full = module_scope spliced in
  report (List.concat_map (check_template full) (templates [] tu.tu_members));
  let arguments = ref [] in
  let second _ _ _ =
    match Queue.take pending with
    | None -> []
    | Some p ->
        let ds, args = check_expansion full p in
        report ds;
        arguments := List.rev_append args !arguments;
        let params =
          List.filter_map
            (fun (param, a) -> binding full ~def_at:p.template_at param a)
            p.pairs
        in
        let x =
          { at = p.site; def_at = p.template_at; params; body = p.members }
        in
        members (body full x) [] p.members
  in
  let tu = { tu_members = walk second [] tu.tu_members } in
  (tu, List.rev !diags, List.rev !arguments)
