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

type t = {
  name : string;
  file : string;
  root : tu_env;
  instances : instance list;
  connections : Topology.connection list;
}

exception Invalid of string

let fail_invalid fmt = Fmt.kstr (fun s -> raise (Invalid s)) fmt

let int_exn ~what env (e : Ast.expr Ast.node) =
  match eval_int env e with
  | Some n -> n
  | None ->
      fail_invalid "%a: %s is not an integer constant" Ast.pp_loc e.loc what

(* The full name of the type [qi] used in [env]. *)
let type_name env (qi : Ast.qual_ident Ast.node) =
  match symbol `Type env qi.data with
  | Some ({ def = Type_def _; _ } as s) -> full_name s
  | Some _ | None ->
      fail_invalid "%a: type %s not found" Ast.pp_loc qi.loc
        (Ast.string_of_qual_ident qi.data)

(* The type [tn] used in [env]. *)
let ty env (tn : Ast.type_name) =
  match tn with
  | Bool -> Bool
  | Int i -> Int i
  | Float f -> Float f
  | String None -> String None
  | String (Some e) -> String (Some (int_exn ~what:"string size" env e))
  | Qual qi -> Named (type_name env qi)

let params env (ps : Ast.formal_param_list) =
  List.map
    (fun ann ->
      let p : Ast.formal_param = (Ast.unannotate ann).Ast.data in
      let ref_ = p.kind = Ref in
      { name = p.name.data; type_ = ty env p.type_.data; ref_ })
    ps

(* The type that the definition [d] in [env] defines. *)
let resolve_def env : type_def -> typedef = function
  | Abstract_def -> Abstract
  | Alias_def tn -> Alias (ty env tn.data)
  | Enum_def e ->
      let rep =
        match e.type_ with Some tn -> ty env tn.data | None -> Int I32
      in
      let _, constants =
        List.fold_left
          (fun (next, acc) ann ->
            let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
            let v =
              match c.value with
              | Some x -> int_exn ~what:"enumerated constant" env (in_enum e x)
              | None -> next
            in
            (v + 1, (c.name.data, v) :: acc))
          (0, []) e.constants
      in
      Enum { rep; constants = List.rev constants }
  | Struct_def s ->
      Struct
        (List.map
           (fun ann ->
             let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
             {
               name = m.name.data;
               type_ = ty env m.type_.data;
               size = Option.map (int_exn ~what:"member size" env) m.size;
             })
           s.members)
  | Array_def a ->
      Array
        {
          size = int_exn ~what:"array size" env a.size;
          elt = ty env a.elt_type.data;
        }

let typedef t name =
  match Topology.definition `Type t.root name with
  | Some (env, { def = Type_def d; _ }) -> (
      try Some (resolve_def env d) with Invalid _ -> None)
  | Some _ | None -> None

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
  match Topology.definition `Port t.root name with
  | Some (env, { def = Port_def p; _ }) -> (
      try
        let return = Option.map (fun r -> ty env r.Ast.data) p.return in
        Some { name; params = params env p.params; return }
      with Invalid _ -> None)
  | Some _ | None -> None

let constant t name =
  match Topology.definition `Value t.root name with
  | Some (env, { def = Constant_def c; _ }) -> eval_int env c.value
  | Some _ | None -> None

(* The ports of [comp], defined in [env], each as the general port it stands
   for. *)
let ports env (comp : Ast.def_component) =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_instance p ->
          let (g : Ast.port_instance_general), special =
            match p with
            | General g -> (g, None)
            | Special s -> (Check_env.general_of_special s, Some s.kind)
          in
          let size =
            match port_size env g with
            | Some n -> n
            | None ->
                fail_invalid "%a: port size is not an integer constant"
                  Ast.pp_loc g.name.loc
          in
          let port_type (qi : Ast.qual_ident Ast.node) =
            Ast.string_of_qual_ident qi.data
          in
          Some
            {
              name = g.name.data;
              kind = g.kind;
              special;
              port_type = Option.map port_type g.port;
              size;
            }
      | _ -> None)
    comp.members

(* The dictionary specifiers of [members], with their identifiers. *)
let dictionary env members =
  Check_comp.dictionary
    (fun e -> Some (int_exn ~what:"identifier" env e))
    members

(* An identifier of [dictionary] is known: [int_exn] fails on one that is not. *)
let known = function Some n -> n | None -> fail_invalid "unknown identifier"

let commands ~base env dict =
  List.filter_map
    (function
      | Ast.Spec_command c, Check_comp.Opcode op ->
          Some
            {
              name = c.name.data;
              opcode = base + known op;
              kind = c.kind;
              params = params env c.params;
            }
      | _ -> None)
    dict

let parameters ~base env dict =
  List.filter_map
    (function
      | Ast.Spec_param p, Check_comp.Param ids ->
          Some
            {
              name = p.name.data;
              id = base + known ids.id;
              type_ = ty env p.type_.data;
              set_opcode = base + known ids.set;
              save_opcode = base + known ids.save;
            }
      | _ -> None)
    dict

(* The signals of the state machine [d], defined in [env]. *)
let signals env (d : Ast.def_state_machine) =
  let env = enter_module env d.name.data in
  let signal ann =
    match ((Ast.unannotate ann).Ast.data : Ast.state_machine_member) with
    | Def_signal s ->
        let type_ =
          Option.map
            (fun (tn : Ast.type_name Ast.node) -> ty env tn.data)
            s.type_
        in
        Some { name = s.name.data; type_ }
    | _ -> None
  in
  Option.map (List.filter_map signal) d.members

(* The state machine instances of [comp], defined in [cenv], whose members
   are in [env]. *)
let state_machines cenv env (comp : Ast.def_component) =
  List.filter_map
    (fun ann ->
      match ((Ast.unannotate ann).Ast.data : Ast.component_member) with
      | Spec_sm_instance s ->
          let machine, sm_env, d =
            match find `State_machine env s.machine.data with
            | Some (sm_env, ({ def = State_machine_def d; _ } as sm)) ->
                (full_name sm, sm_env, d)
            | Some _ | None ->
                fail_invalid "%a: state machine %s not found" Ast.pp_loc
                  s.machine.loc
                  (Ast.string_of_qual_ident s.machine.data)
          in
          Some
            {
              name = s.name.data;
              machine;
              priority =
                Option.map
                  (int_exn ~what:"state machine priority" cenv)
                  s.priority;
              queue_full = Topology.queue_full s.queue_full;
              signals = signals sm_env d;
            }
      | _ -> None)
    comp.members

let phase_name (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Dot (_, id) -> id.data
  | Ast.Ident id -> id.data
  | _ -> fail_invalid "%a: a phase is a constant" Ast.pp_loc e.loc

let events ~base env dict =
  List.filter_map
    (function
      | Ast.Spec_event e, Check_comp.Id i ->
          let params = params env e.params in
          Some
            {
              name = e.name.data;
              id = base + known i;
              severity = e.severity;
              params;
            }
      | _ -> None)
    dict

let channels ~base env dict =
  List.filter_map
    (function
      | Ast.Spec_tlm_channel c, Check_comp.Id i ->
          let type_ = ty env c.type_.data in
          Some { name = c.name.data; id = base + known i; type_ }
      | _ -> None)
    dict

let resolve_instance ctx full =
  match Topology.instance_def ctx full with
  | Error msg -> fail_invalid "%s: %s" full msg
  | Ok
      {
        inst = i;
        inst_env = ienv;
        comp_name = component;
        comp;
        comp_env = cenv;
      } ->
      let comp = Topology.resolve_component cenv comp in
      let env = enter_module cenv comp.name.data in
      let opt e = Option.map (int_exn ~what:"instance constant" ienv) e in
      let base = int_exn ~what:"base id" ienv i.base_id in
      let dict = dictionary env comp.members in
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
        impl_type = Option.map (fun (s : string Ast.node) -> s.data) i.impl_type;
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
        commands = commands ~base env dict;
        events = events ~base env dict;
        channels = channels ~base env dict;
        params = parameters ~base env dict;
        state_machines = state_machines cenv env comp;
      }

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
  match Topology.definition `Instance root name with
  | Some (env, { def = Topology_def topo; _ }) -> (
      let ctx = Topology.ctx root in
      let scope =
        match List.rev (String.split_on_char '.' name) with
        | t :: ms ->
            List.rev_map (fun m -> (`Module, m)) ms @ [ (`Topology, t) ]
        | [] -> []
      in
      let errors =
        Check_topo.check_topology ~scope ~unconnected:Off ~sync_cycle:Off ctx
          env topo
        |> List.filter (fun (d : Check_env.diagnostic) -> d.severity = `Error)
      in
      match errors with
      | { loc; msg; _ } :: _ ->
          Fmt.kstr Result.error "%a: %s" Ast.pp_loc loc msg
      | [] -> (
          let expanded = Topology.expand ctx name env topo in
          try
            let names =
              Topology.instance_names expanded.members
              |> List.map fst
              |> List.sort_uniq String.compare
            in
            let instances = List.map (resolve_instance ctx) names in
            let connections = Topology.connections expanded in
            check_numbers connections;
            Ok { name; file = topo.name.loc.file; root; instances; connections }
          with Invalid msg -> Result.error msg))
  | Some _ | None -> Fmt.kstr Result.error "%s: no such topology" name

let name t = t.name
let file t = t.file
let instances t = t.instances

let instance t name =
  List.find_opt (fun (i : instance) -> String.equal i.name name) t.instances

let connections t = t.connections
