(** Implied uses of framework definitions.

    A string type name uses the type [FwSizeStoreType], and the constant
    [FW_FIXED_LENGTH_STRING_SIZE] when it has no size; a special port instance
    uses the [Fw] port of its kind. These uses name definitions from the top of
    the model, wherever they occur. This module is internal to the [fpp]
    library. *)

open Check_env
open Check_tu_env

(* ── Uses ──────────────────────────────────────────────────────────── *)

type use = { kind : symbol_kind; name : string list; why : string }

let of_type_name : Ast.type_name -> _ = function
  | Ast.String size ->
      let store =
        { kind = Type; name = [ "FwSizeStoreType" ]; why = "a string type" }
      in
      if Option.is_some size then [ store ]
      else
        [
          store;
          {
            kind = Constant;
            name = [ "FW_FIXED_LENGTH_STRING_SIZE" ];
            why = "a string type with no size";
          };
        ]
  | Ast.Bool | Ast.Float _ | Ast.Int _ | Ast.Qual _ -> []

let of_special_port (s : Ast.port_instance_special) =
  {
    kind = Port;
    name = String.split_on_char '.' (special_port_type s.kind);
    why = Fmt.str "the special port '%s'" s.name.data;
  }

let qual_ident loc use =
  match use.name with
  | [] -> invalid_arg "Check_implied.qual_ident"
  | x :: rest ->
      List.fold_left
        (fun q y -> Ast.Qualified (Ast.node loc q, Ast.node loc y))
        (Ast.Absolute (Ast.node loc x))
        rest

(* ── Uses of the model ─────────────────────────────────────────────── *)

(* The implied uses of a model, with their locations: those of its type names,
   including the type names of [sizeof] expressions and of string sizes, and
   those of its special port instances. The members of a template are used
   where it is expanded. *)

let rec expr (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Sizeof t -> type_name t
  | Ast.Literal _ | Ast.Ident _ | Ast.Absolute_ident _ -> []
  | Ast.Paren e | Ast.Unop (_, e) | Ast.Dot (e, _) -> expr e
  | Ast.Binop (a, _, b) | Ast.Subscript (a, b) -> expr a @ expr b
  | Ast.Array es -> List.concat_map expr es
  | Ast.Struct ms ->
      List.concat_map
        (fun (m : Ast.struct_member Ast.node) -> expr m.data.value)
        ms

and type_name (t : Ast.type_name Ast.node) =
  List.map (fun u -> (t.loc, u)) (of_type_name t.data)
  @ match t.data with Ast.String (Some e) -> expr e | _ -> []

let opt f = function Some x -> f x | None -> []
let each f l = List.concat_map (fun ann -> f (Ast.unannotate ann).Ast.data) l

(* [each] with the location of each member. *)
let each_at f l =
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      f n.Ast.loc n.data)
    l

let params (ps : Ast.formal_param_list) =
  each (fun (p : Ast.formal_param) -> type_name p.type_) ps

let def_array (a : Ast.def_array) =
  expr a.size @ type_name a.elt_type @ opt expr a.default

let def_enum (e : Ast.def_enum) =
  opt type_name e.type_
  @ each (fun (c : Ast.def_enum_constant) -> opt expr c.value) e.constants
  @ opt expr e.default

let def_struct (s : Ast.def_struct) =
  each
    (fun (m : Ast.struct_type_member) -> type_name m.type_ @ opt expr m.size)
    s.members
  @ opt expr s.default

(* A port instance at [loc]. *)
let port_instance loc : Ast.spec_port_instance -> _ = function
  | General g -> opt expr g.size @ opt expr g.priority
  | Special s -> (loc, of_special_port s) :: opt expr s.priority

let state_machine_member : Ast.state_machine_member -> _ = function
  | Def_action { type_; _ } | Def_guard { type_; _ } | Def_signal { type_; _ }
    ->
      opt type_name type_
  | Def_alias_type t -> type_name t.type_
  | Def_array a -> def_array a
  | Def_constant c -> expr c.value
  | Def_enum e -> def_enum e
  | Def_struct s -> def_struct s
  | Def_abs_type _ | Def_choice _ | Def_state _ | Initial _ | Include _ -> []

let def_state_machine (sm : Ast.def_state_machine) =
  opt (each state_machine_member) sm.members

let component_member loc : Ast.component_member -> _ = function
  | Def_alias_type t -> type_name t.type_
  | Def_array a -> def_array a
  | Def_constant c -> expr c.value
  | Def_enum e -> def_enum e
  | Def_state_machine sm -> def_state_machine sm
  | Def_struct s -> def_struct s
  | Spec_command c -> params c.params @ opt expr c.opcode @ opt expr c.priority
  | Spec_container c -> opt expr c.id @ opt expr c.default_priority
  | Spec_event e ->
      params e.params @ opt expr e.id
      @ opt
          (fun (t : Ast.event_throttle) -> expr t.count @ opt expr t.every)
          e.throttle
  | Spec_internal_port p -> params p.params @ opt expr p.priority
  | Spec_param p ->
      type_name p.type_ @ opt expr p.default @ opt expr p.id
      @ opt expr p.set_opcode @ opt expr p.save_opcode
  | Spec_port_instance p -> port_instance loc p
  | Spec_record r -> type_name r.type_ @ opt expr r.id
  | Spec_sm_instance s -> opt expr s.priority
  | Spec_tlm_channel t ->
      let limits = List.concat_map (fun (_, e) -> expr e) in
      type_name t.type_ @ opt expr t.id @ limits t.low @ limits t.high
  | Def_abs_type _ | Spec_port_matching _ | Spec_include _
  | Spec_import_interface _ ->
      []

let def_component_instance (i : Ast.def_component_instance) =
  expr i.base_id @ opt expr i.queue_size @ opt expr i.stack_size
  @ opt expr i.priority @ opt expr i.cpu
  @ each (fun (s : Ast.spec_init) -> expr s.phase) i.init

let topology_member : Ast.topology_member -> _ = function
  | Comp_instance c -> List.concat_map (fun (_, e) -> expr e) c.params
  | Connection_graph (Direct d) ->
      each
        (fun (c : Ast.connection) ->
          opt expr c.from_index @ opt expr c.to_index)
        d.graph_connections
  | Tlm_packet_set s ->
      each
        (function
          | Ast.Packet p -> opt expr p.id @ expr p.group | Ast.Include _ -> [])
        s.members
  | Connection_graph (Pattern _) | Include _ | Port _ | Top_import _ -> []

let template_param : Ast.template_param -> _ = function
  | Constant_param { type_; _ } -> type_name type_
  | Instance_param _ | Type_param _ -> []

let rec module_member : Ast.module_member -> _ = function
  | Def_alias_type t -> type_name t.type_
  | Def_array a -> def_array a
  | Def_component c -> each_at component_member c.members
  | Def_component_instance i -> def_component_instance i
  | Def_constant c -> expr c.value
  | Def_enum e -> def_enum e
  | Def_interface i ->
      each_at
        (fun loc -> function
          | Ast.Port_instance p -> port_instance loc p | Ast.Import _ -> [])
        i.members
  | Def_module m -> each module_member m.members
  | Def_module_template t -> each template_param t.params
  | Def_port p -> params p.params @ opt type_name p.return
  | Def_state_machine sm -> def_state_machine sm
  | Def_struct s -> def_struct s
  | Def_topology t -> each topology_member t.members
  | Def_abs_type _ | Def_system _ | Spec_include _ | Spec_loc _
  | Spec_template_expand _ ->
      []

(* ── Check ─────────────────────────────────────────────────────────── *)

let check ~scope env (loc, use) =
  match symbol ~want:[ use.kind ] env (qual_ident loc use) with
  | Some s when s.kind = use.kind -> []
  | _ ->
      [
        errorf ~sm_name:scope loc "undefined %s '%s', which %s requires"
          (string_of_symbol_kind use.kind)
          (String.concat "." use.name)
          use.why;
      ]

let run ~scope env ~type_args members =
  let uses = each module_member members @ List.concat_map type_name type_args in
  List.sort_uniq compare uses |> List.concat_map (check ~scope env)
