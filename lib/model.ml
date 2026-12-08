(** The resolved model of a topology. *)

open Check_tu_env

type ty =
  | Bool
  | Int of Ast.type_int
  | Float of Ast.type_float
  | String of int option
  | Named of string

type member = { name : string; type_ : ty; size : int option }

type typedef =
  | Alias of ty
  | Enum of { rep : ty; constants : (string * int) list }
  | Struct of member list
  | Array of { size : int; elt : ty }
  | Abstract

let string_of_int_type : Ast.type_int -> string = function
  | I8 -> "I8"
  | I16 -> "I16"
  | I32 -> "I32"
  | I64 -> "I64"
  | U8 -> "U8"
  | U16 -> "U16"
  | U32 -> "U32"
  | U64 -> "U64"

let pp_ty ppf = function
  | Bool -> Fmt.string ppf "bool"
  | Int i -> Fmt.string ppf (string_of_int_type i)
  | Float F32 -> Fmt.string ppf "F32"
  | Float F64 -> Fmt.string ppf "F64"
  | String None -> Fmt.string ppf "string"
  | String (Some n) -> Fmt.pf ppf "string size %d" n
  | Named n -> Fmt.string ppf n

type param = { name : string; type_ : ty; ref_ : bool }
type port_def = { name : string; params : param list; return : ty option }

type port = {
  name : string;
  kind : Ast.general_port_kind;
  special : Ast.special_port_kind option;
  port_type : string option;
  size : int;
}

let special_port_type : Ast.special_port_kind -> string = function
  | Command_recv -> "Fw.Cmd"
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

type command = {
  name : string;
  opcode : int;
  kind : Ast.command_kind;
  params : param list;
}

type event = {
  name : string;
  id : int;
  severity : Ast.event_severity;
  params : param list;
}

type channel = { name : string; id : int; type_ : ty }

type parameter = {
  name : string;
  id : int;
  type_ : ty;
  set_opcode : int;
  save_opcode : int;
}

type signal = { name : string; type_ : ty option }

type state_machine = {
  name : string;
  machine : string;
  priority : int option;
  queue_full : Ast.queue_full;
  signals : signal list option;
}

type instance = {
  name : string;
  component : string;
  component_kind : Ast.component_kind;
  base_id : int;
  queue_size : int option;
  stack_size : int option;
  priority : int option;
  cpu : int option;
  impl_type : string option;
  impl_file : string option;
  file : string;
  component_file : string;
  phases : (string * string) list;
  ports : port list;
  commands : command list;
  events : event list;
  channels : channel list;
  params : parameter list;
  state_machines : state_machine list;
}

(* A type definition, with the scope that resolves the names it uses. *)
type def = {
  env : tu_env;
  scope : string list;  (** The scope of the names it uses, see [type_name]. *)
  def :
    [ `Abs
    | `Alias of Ast.type_name Ast.node
    | `Enum of Ast.def_enum
    | `Struct of Ast.def_struct
    | `Array of Ast.def_array
    | `Typedef of typedef ];
}

type t = {
  name : string;
  file : string;
  root : tu_env;
  instances : instance list;
  connections : Topology.connection list;
  defs : (string, def) Hashtbl.t;
}

exception Invalid of string

let fail_invalid fmt = Fmt.kstr (fun s -> raise (Invalid s)) fmt
let module_env root path = List.fold_left enter_module root path

(* The scope of the members of the definition [full]: its name and the names
   around it, innermost first. *)
let scope_of full = List.rev (String.split_on_char '.' full)

(* The definition whose full name is [full], with the scope of the names that
   it uses. Each module of [full] must exist, and the definition must be in the
   last one, not in a module around it. *)
let lookup root field full =
  let ids = List.map (Ast.node Ast.dummy_loc) (String.split_on_char '.' full) in
  find root field (Ast.qual_ident_of_list ids)

(* ── Evaluation ────────────────────────────────────────────────────── *)

let eval_int env (e : Ast.expr Ast.node) =
  match eval_expr ~scope:"" env e with
  | Int n, [] -> Some n
  | Float f, [] when Float.is_integer f -> Some (int_of_float f)
  | _ -> None

let int_exn ~what env (e : Ast.expr Ast.node) =
  match eval_int env e with
  | Some n -> n
  | None ->
      fail_invalid "%s:%d:%d: %s is not an integer constant" e.loc.file
        e.loc.line e.loc.col what

(* ── Types ─────────────────────────────────────────────────────────── *)

(* [type_name t ~scope qi] is the full name of the type [qi] used in [scope],
   the names of the module, component or state machine around the use and of
   those around it, innermost first: [qi] in the innermost of them that defines
   it. *)
let type_name t ~scope (qi : Ast.qual_ident Ast.node) =
  let name = Ast.string_of_qual_ident qi.data in
  let rec find = function
    | [] when Hashtbl.mem t.defs name -> name
    | [] ->
        fail_invalid "%s:%d:%d: type %s not found" qi.loc.file qi.loc.line
          qi.loc.col name
    | _ :: outer as scope ->
        let full = String.concat "." (List.rev_append scope [ name ]) in
        if Hashtbl.mem t.defs full then full else find outer
  in
  find scope

(* [ty t ~scope env tn] is the type [tn] used in [scope] (see [type_name]),
   whose constants are those of [env]. *)
let ty t ~scope env (tn : Ast.type_name) =
  match tn with
  | Bool -> Bool
  | Int i -> Int i
  | Float f -> Float f
  | String None -> String None
  | String (Some e) -> String (Some (int_exn ~what:"string size" env e))
  | Qual qi -> Named (type_name t ~scope qi)

let params t ~scope env (ps : Ast.formal_param_list) =
  List.map
    (fun ann ->
      let p : Ast.formal_param = (Ast.unannotate ann).Ast.data in
      let ref_ = p.kind = Ref in
      { name = p.name.data; type_ = ty t ~scope env p.type_.data; ref_ })
    ps

let add_def defs ~env path name def =
  Hashtbl.replace defs
    (String.concat "." (path @ [ name ]))
    { env; scope = List.rev path; def }

(* The state enum of the state machine body [members] (FPP: "The State
   Enum"): an uninitialized constant, then its leaf states in lexical order,
   represented by the smallest unsigned integer type that holds their number
   plus one. *)
let state_enum members =
  let rec leaves prefix (st : Ast.def_state) =
    let name = prefix ^ st.name.data in
    match Check_env.collect_substates st with
    | [] -> [ name ]
    | subs -> List.concat_map (leaves (name ^ "_")) subs
  in
  let states =
    List.concat_map (leaves "") (Check_env.collect_sm_states members)
  in
  let n = List.length states + 1 in
  let rep : Ast.type_int =
    if n <= 0xFF then U8
    else if n <= 0xFFFF then U16
    else if n <= 0xFFFF_FFFF then U32
    else U64
  in
  Enum
    {
      rep = Int rep;
      constants =
        List.mapi (fun i s -> (s, i)) ("__FPRIME_UNINITIALIZED" :: states);
    }

let index_state_machine defs ~env path (d : Ast.def_state_machine) =
  let add = add_def defs ~env path in
  Option.iter (fun ms -> add "State" (`Typedef (state_enum ms))) d.members;
  List.iter
    (fun ann ->
      match ((Ast.unannotate ann).Ast.data : Ast.state_machine_member) with
      | Def_abs_type d -> add d.name.data `Abs
      | Def_alias_type d -> add d.name.data (`Alias d.type_)
      | Def_enum d -> add d.name.data (`Enum d)
      | Def_struct d -> add d.name.data (`Struct d)
      | Def_array d -> add d.name.data (`Array d)
      | _ -> ())
    (Option.value ~default:[] d.members)

let index_component defs ~env path (c : Ast.def_component) =
  let add = add_def defs ~env path in
  List.iter
    (fun ann ->
      match ((Ast.unannotate ann).Ast.data : Ast.component_member) with
      | Def_state_machine d ->
          index_state_machine defs ~env (path @ [ d.name.data ]) d
      | Def_abs_type d -> add d.name.data `Abs
      | Def_alias_type d -> add d.name.data (`Alias d.type_)
      | Def_enum d -> add d.name.data (`Enum d)
      | Def_struct d -> add d.name.data (`Struct d)
      | Def_array d -> add d.name.data (`Array d)
      | _ -> ())
    c.members

(* The type definitions of [tu], by full name: those of its modules, of its
   components and of its state machines. *)
let index_defs root (tu : Ast.translation_unit) =
  let defs = Hashtbl.create 256 in
  let rec walk path members =
    let env = module_env root path in
    let add = add_def defs ~env path in
    List.iter
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_module m -> walk (path @ [ m.name.data ]) m.members
        | Ast.Def_component c ->
            index_component defs ~env (path @ [ c.name.data ]) c
        | Ast.Def_state_machine d ->
            index_state_machine defs ~env (path @ [ d.name.data ]) d
        | Ast.Def_abs_type d -> add d.name.data `Abs
        | Ast.Def_alias_type d -> add d.name.data (`Alias d.type_)
        | Ast.Def_enum d -> add d.name.data (`Enum d)
        | Ast.Def_struct d -> add d.name.data (`Struct d)
        | Ast.Def_array d -> add d.name.data (`Array d)
        | _ -> ())
      members
  in
  walk [] (merge_modules tu.tu_members);
  defs

let resolve_def t { env; scope; def } =
  match def with
  | `Typedef d -> d
  | `Abs -> Abstract
  | `Alias tn -> Alias (ty t ~scope env tn.data)
  | `Enum (e : Ast.def_enum) ->
      let rep =
        match e.type_ with
        | Some tn -> ty t ~scope env tn.data
        | None -> Int I32
      in
      let _, constants =
        List.fold_left
          (fun (next, acc) ann ->
            let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
            let v =
              match c.value with
              | Some e -> int_exn ~what:"enumerated constant" env e
              | None -> next
            in
            (v + 1, (c.name.data, v) :: acc))
          (0, []) e.constants
      in
      Enum { rep; constants = List.rev constants }
  | `Struct (s : Ast.def_struct) ->
      Struct
        (List.map
           (fun ann ->
             let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
             {
               name = m.name.data;
               type_ = ty t ~scope env m.type_.data;
               size = Option.map (int_exn ~what:"member size" env) m.size;
             })
           s.members)
  | `Array (a : Ast.def_array) ->
      Array
        {
          size = int_exn ~what:"array size" env a.size;
          elt = ty t ~scope env a.elt_type.data;
        }

let typedef t name =
  match Hashtbl.find_opt t.defs name with
  | None -> None
  | Some d -> ( try Some (resolve_def t d) with Invalid _ -> None)

let named acc = function
  | Named n -> n :: acc
  | Bool | Int _ | Float _ | String _ -> acc

let uses = function
  | Alias ty -> named [] ty
  | Enum { rep; _ } -> named [] rep
  | Struct ms ->
      List.fold_left (fun acc (m : member) -> named acc m.type_) [] ms
  | Array { elt; _ } -> named [] elt
  | Abstract -> []

let typedefs t tys =
  let seen = Hashtbl.create 64 in
  let rec go acc = function
    | [] -> List.rev acc
    | n :: rest when Hashtbl.mem seen n -> go acc rest
    | n :: rest -> (
        Hashtbl.replace seen n ();
        match typedef t n with
        | None -> go acc rest
        | Some d -> go ((n, d) :: acc) (rest @ List.rev (uses d)))
  in
  go [] (List.rev (List.fold_left named [] tys))

let port_def t name =
  match lookup t.root (fun env -> env.port_defs) name with
  | None -> None
  | Some (env, (p : Ast.def_port)) -> (
      let scope = List.tl (scope_of name) in
      try
        let return =
          Option.map (fun r -> ty t ~scope env r.Ast.data) p.return
        in
        Some { name; params = params t ~scope env p.params; return }
      with Invalid _ -> None)

let constant t name =
  match lookup t.root (fun env -> env.constants) name with
  | None -> None
  | Some (env, (c : Ast.def_constant)) -> eval_int env c.value

(* ── Components────────────────────────────────────────────────────── *)

let input_kind : Ast.special_input_kind -> Ast.general_port_kind = function
  | Async -> Async_input
  | Guarded -> Guarded_input
  | Sync -> Sync_input

let ports env (comp : Ast.def_component) =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_instance (General g) ->
          let size =
            match g.size with
            | None -> 1
            | Some e -> int_exn ~what:"port size" env e
          in
          Some
            {
              name = g.name.data;
              kind = g.kind;
              special = None;
              port_type =
                Option.map
                  (fun (qi : Ast.qual_ident Ast.node) ->
                    Ast.string_of_qual_ident qi.data)
                  g.port;
              size;
            }
      | Ast.Spec_port_instance (Special s) ->
          (* A command recv port is an input without a kind, sync in the
             generated code; the other special ports without one are outputs. *)
          let kind =
            match (s.input_kind, s.kind) with
            | Some k, _ -> input_kind k
            | None, Command_recv -> Sync_input
            | None, _ -> Output
          in
          Some
            {
              name = s.name.data;
              kind;
              special = Some s.kind;
              port_type = Some (special_port_type s.kind);
              size = 1;
            }
      | _ -> None)
    comp.members

(* The identifiers of a kind of member: the one given, or one more than the
   one before. *)
let numbered ~base env pick members =
  let _, items =
    List.fold_left
      (fun (next, acc) ann ->
        match pick (Ast.unannotate ann).Ast.data with
        | None -> (next, acc)
        | Some (id, x) ->
            let id =
              match id with
              | Some e -> int_exn ~what:"identifier" env e
              | None -> next
            in
            (id + 1, x (base + id) :: acc))
      (0, []) members
  in
  List.rev items

(* Commands and parameter opcodes share one sequence. *)
let opcodes ~base t ~scope env members =
  let _, cmds, prms =
    List.fold_left
      (fun (next, cmds, prms) ann ->
        let opcode e next =
          match e with Some e -> int_exn ~what:"opcode" env e | None -> next
        in
        match (Ast.unannotate ann).Ast.data with
        | Ast.Spec_command c ->
            let op = opcode c.opcode next in
            let cmd =
              {
                name = c.name.data;
                opcode = base + op;
                kind = c.kind;
                params = params t ~scope env c.params;
              }
            in
            (op + 1, cmd :: cmds, prms)
        | Ast.Spec_param p ->
            let set = opcode p.set_opcode next in
            let save = opcode p.save_opcode (set + 1) in
            (save + 1, cmds, (p, base + set, base + save) :: prms)
        | _ -> (next, cmds, prms))
      (0, [], []) members
  in
  (List.rev cmds, List.rev prms)

let parameters ~base t ~scope env members prms =
  let ids =
    numbered ~base env
      (function
        | Ast.Spec_param p -> Some (p.id, fun id -> (p.name.data, id))
        | _ -> None)
      members
  in
  List.map2
    (fun ((p : Ast.spec_param), set_opcode, save_opcode) (_, id) ->
      {
        name = p.name.data;
        id;
        type_ = ty t ~scope env p.type_.data;
        set_opcode;
        save_opcode;
      })
    prms ids

(* The full name of the state machine [qi] used in the component [comp], whose
   full name is [component], defined in [cenv]; and its definition with the
   scope of the constants that it uses. A state machine of the component is
   found first, then one in the scope of the component. *)
let sm_definition ~component cenv (comp : Ast.def_component)
    (qi : Ast.qual_ident Ast.node) =
  let in_component name =
    List.find_map
      (fun ann ->
        match ((Ast.unannotate ann).Ast.data : Ast.component_member) with
        | Def_state_machine d when d.name.data = name -> Some d
        | _ -> None)
      comp.members
  in
  let here =
    match qi.data with
    | Ast.Unqualified id ->
        Option.map
          (fun d -> (component ^ "." ^ id.data, cenv, d))
          (in_component id.data)
    | Ast.Qualified _ | Ast.Absolute _ -> None
  in
  match here with
  | Some r -> r
  | None -> (
      let full =
        match symbol ~want:[ State_machine ] cenv qi.data with
        | Some { kind = State_machine; full_name; _ } -> full_name
        | _ -> Ast.string_of_qual_ident qi.data
      in
      match find cenv (fun env -> env.state_machines) qi.data with
      | Some (env, d) -> (full, env, d)
      | None ->
          fail_invalid "%s:%d:%d: state machine %s not found" qi.loc.file
            qi.loc.line qi.loc.col
            (Ast.string_of_qual_ident qi.data))

(* The signals of the state machine [d], whose full name is [full]. *)
let signals t full env (d : Ast.def_state_machine) =
  let scope = scope_of full in
  let signal ann =
    match ((Ast.unannotate ann).Ast.data : Ast.state_machine_member) with
    | Def_signal s ->
        let type_ =
          Option.map
            (fun (tn : Ast.type_name Ast.node) -> ty t ~scope env tn.data)
            s.type_
        in
        Some { name = s.name.data; type_ }
    | _ -> None
  in
  Option.map (List.filter_map signal) d.members

(* The state machine instances of [comp], whose full name is [component],
   defined in [cenv]. *)
let state_machines t ~component cenv (comp : Ast.def_component) =
  List.filter_map
    (fun ann ->
      match ((Ast.unannotate ann).Ast.data : Ast.component_member) with
      | Spec_sm_instance s ->
          let machine, env, d = sm_definition ~component cenv comp s.machine in
          Some
            {
              name = s.name.data;
              machine;
              priority =
                Option.map
                  (int_exn ~what:"state machine priority" cenv)
                  s.priority;
              (* FPP: an instance with no queue full behavior asserts *)
              queue_full =
                (match s.queue_full with Some q -> q.data | None -> Assert);
              signals = signals t machine env d;
            }
      | _ -> None)
    comp.members

let phase_name (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Dot (_, id) -> id.data
  | Ast.Ident id -> id.data
  | _ ->
      fail_invalid "%s:%d:%d: a phase is a constant" e.loc.file e.loc.line
        e.loc.col

let events ~base t ~scope env members =
  numbered ~base env
    (function
      | Ast.Spec_event e ->
          let params = params t ~scope env e.params in
          Some
            ( e.id,
              fun id ->
                { name = e.name.data; id; severity = e.severity; params } )
      | _ -> None)
    members

let channels ~base t ~scope env members =
  numbered ~base env
    (function
      | Ast.Spec_tlm_channel c ->
          let type_ = ty t ~scope env c.type_.data in
          Some (c.id, fun id -> { name = c.name.data; id; type_ })
      | _ -> None)
    members

let resolve_instance t full =
  match lookup t.root (fun env -> env.instances) full with
  | None -> fail_invalid "%s: no such instance" full
  | Some (ienv, (i : Ast.def_component_instance)) -> (
      match find ienv (fun env -> env.components) i.component.data with
      | None ->
          fail_invalid "%s: component %s not found" full
            (Ast.string_of_qual_ident i.component.data)
      | Some (cenv, comp) ->
          let component =
            match symbol ~want:[ Component ] ienv i.component.data with
            | Some { kind = Component; full_name; _ } -> full_name
            | _ -> Ast.string_of_qual_ident i.component.data
          in
          let comp = Topology.resolve_component cenv comp in
          let scope = scope_of component in
          let opt e = Option.map (int_exn ~what:"instance constant" ienv) e in
          let base = int_exn ~what:"base id" ienv i.base_id in
          let commands, prms = opcodes ~base t ~scope cenv comp.members in
          let rel_file f =
            if Filename.is_relative f then
              Filename.concat (Filename.dirname i.name.loc.file) f
            else f
          in
          {
            name = full;
            component;
            component_kind = comp.kind;
            base_id = base;
            queue_size = opt i.queue_size;
            stack_size = opt i.stack_size;
            priority = opt i.priority;
            cpu = opt i.cpu;
            impl_type =
              Option.map (fun (s : string Ast.node) -> s.data) i.impl_type;
            impl_file =
              Option.map (fun (s : string Ast.node) -> rel_file s.data) i.file;
            file = i.name.loc.file;
            component_file = comp.name.loc.file;
            phases =
              List.map
                (fun ann ->
                  let s = (Ast.unannotate ann).Ast.data in
                  (phase_name s.Ast.phase, s.code.data))
                i.init;
            ports = ports cenv comp;
            commands;
            events = events ~base t ~scope cenv comp.members;
            channels = channels ~base t ~scope cenv comp.members;
            params = parameters ~base t ~scope cenv comp.members prms;
            state_machines = state_machines t ~component cenv comp;
          })

(* ── Topologies ────────────────────────────────────────────────────── *)

let check_numbers (cs : Topology.connection list) =
  List.iter
    (fun (c : Topology.connection) ->
      let check (e : Topology.endpoint) =
        if e.index = None then
          fail_invalid "%s.%s: no port number left for a connection in graph %s"
            e.instance e.port c.graph
      in
      check c.from;
      check c.to_)
    cs

let v (tu : Ast.translation_unit) name =
  let root = build_tu_env tu.tu_members in
  match lookup root (fun env -> env.topologies) name with
  | None -> Fmt.kstr Result.error "%s: no such topology" name
  | Some (env, topo) -> (
      let ctx = Topology.ctx root in
      let errors =
        Check_topo.check_topology ~scope:name ~unconnected:Off ~sync_cycle:Off
          ctx env topo ~full_name:name
        |> List.filter (fun (d : Check_env.diagnostic) -> d.severity = `Error)
      in
      match errors with
      | { loc; msg; _ } :: _ ->
          Fmt.kstr Result.error "%s:%d:%d: %s" loc.file loc.line loc.col msg
      | [] -> (
          let expanded = Topology.expand ctx name env topo in
          let defs = index_defs root tu in
          let t =
            {
              name;
              file = topo.name.loc.file;
              root;
              instances = [];
              connections = [];
              defs;
            }
          in
          try
            let names =
              Topology.instance_names expanded.members
              |> List.map fst
              |> List.sort_uniq String.compare
            in
            let instances = List.map (resolve_instance t) names in
            let connections =
              Topology.connections expanded.env expanded.members
            in
            check_numbers connections;
            Ok { t with instances; connections }
          with Invalid msg -> Result.error msg))

let name t = t.name
let file t = t.file
let instances t = t.instances

let instance t name =
  List.find_opt (fun (i : instance) -> String.equal i.name name) t.instances

let connections t = t.connections
