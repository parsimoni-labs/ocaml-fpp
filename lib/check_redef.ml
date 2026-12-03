(** Redefinition detection for TU-level definitions.

    Detects duplicate declarations at each scope level: modules, components,
    enums, structs. This module is internal to the [fpp] library. *)

open Check_env

(* ── Scope-level duplicate checks ─────────────────────────────────── *)

(** The name spaces of a definition. The same name can be defined once in each.
*)
let definition = function
  | Ast.Mod_def_abs_type t -> Some (t.abs_name, [ `Type ])
  | Ast.Mod_def_alias_type t -> Some (t.alias_name, [ `Type ])
  | Ast.Mod_def_array a -> Some (a.array_name, [ `Type ])
  | Ast.Mod_def_struct s -> Some (s.struct_name, [ `Type ])
  | Ast.Mod_def_enum e -> Some (e.enum_name, [ `Type; `Value ])
  | Ast.Mod_def_constant c -> Some (c.const_name, [ `Value ])
  | Ast.Mod_def_port p -> Some (p.port_name, [ `Port ])
  | Ast.Mod_def_component c -> Some (c.comp_name, [ `Type; `Value ])
  | Ast.Mod_def_state_machine sm -> Some (sm.sm_name, [ `Type; `Value ])
  | Ast.Mod_def_component_instance i -> Some (i.inst_name, [ `Instance ])
  | Ast.Mod_def_topology t -> Some (t.topo_name, [ `Instance ])
  | Ast.Mod_def_interface i -> Some (i.intf_name, [ `Interface ])
  | Ast.Mod_def_module m ->
      Some (m.module_name, [ `Type; `Value; `Port; `Interface; `Instance ])
  | Ast.Mod_def_system s -> Some (s.sys_name, [ `System ])
  | Ast.Mod_spec_loc _ | Ast.Mod_spec_include _ -> None

(** Names that [definition] puts twice in the same space. *)
let duplicates ~scope definition members =
  let seen = Hashtbl.create 16 in
  List.filter_map
    (fun ann ->
      match definition (Ast.unannotate ann).Ast.data with
      | None -> None
      | Some ((id : Ast.ident Ast.node), spaces) -> (
          let key space = (id.data, space) in
          let previous =
            List.find_map (fun s -> Hashtbl.find_opt seen (key s)) spaces
          in
          match previous with
          | Some (prev : Ast.loc) ->
              Some
                (errorf ~sm_name:scope id.loc
                   "duplicate definition '%s' (first defined at %s:%d:%d)"
                   id.data prev.file prev.line prev.col)
          | None ->
              List.iter (fun s -> Hashtbl.replace seen (key s) id.loc) spaces;
              None))
    members

let check_enum_constant_redefs ~scope (e : Ast.def_enum) =
  let seen = Hashtbl.create 8 in
  let diags = ref [] in
  List.iter
    (fun ann ->
      let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
      let name = c.enum_const_name.data in
      let loc = c.enum_const_name.loc in
      match Hashtbl.find_opt seen name with
      | Some prev_loc ->
          diags :=
            error ~sm_name:scope loc
              (Fmt.str
                 "duplicate enum constant '%s' (first defined at %s:%d:%d)" name
                 prev_loc.Ast.file prev_loc.line prev_loc.col)
            :: !diags
      | None -> Hashtbl.replace seen name loc)
    e.enum_constants;
  List.rev !diags

let check_struct_member_redefs ~scope (s : Ast.def_struct) =
  let seen = Hashtbl.create 8 in
  let diags = ref [] in
  List.iter
    (fun ann ->
      let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
      let name = m.struct_mem_name.data in
      let loc = m.struct_mem_name.loc in
      match Hashtbl.find_opt seen name with
      | Some prev_loc ->
          diags :=
            error ~sm_name:scope loc
              (Fmt.str
                 "duplicate struct member '%s' (first defined at %s:%d:%d)" name
                 prev_loc.Ast.file prev_loc.line prev_loc.col)
            :: !diags
      | None -> Hashtbl.replace seen name loc)
    s.struct_members;
  List.rev !diags

let component_definition = function
  | Ast.Comp_def_abs_type t -> Some (t.abs_name, [ `Type ])
  | Ast.Comp_def_alias_type t -> Some (t.alias_name, [ `Type ])
  | Ast.Comp_def_array a -> Some (a.array_name, [ `Type ])
  | Ast.Comp_def_struct s -> Some (s.struct_name, [ `Type ])
  | Ast.Comp_def_enum e -> Some (e.enum_name, [ `Type; `Value ])
  | Ast.Comp_def_constant c -> Some (c.const_name, [ `Value ])
  | Ast.Comp_def_state_machine sm -> Some (sm.sm_name, [ `Type; `Value ])
  | Ast.Comp_spec_command c -> Some (c.cmd_name, [ `Command ])
  | Ast.Comp_spec_event e -> Some (e.event_name, [ `Event ])
  | Ast.Comp_spec_param p -> Some (p.param_name, [ `Param ])
  | Ast.Comp_spec_tlm_channel t -> Some (t.tlm_name, [ `Telemetry ])
  | Ast.Comp_spec_container c -> Some (c.container_name, [ `Container ])
  | Ast.Comp_spec_record r -> Some (r.record_name, [ `Record ])
  | Ast.Comp_spec_port_instance (Port_general g) -> Some (g.gen_name, [ `Port ])
  | Ast.Comp_spec_port_instance (Port_special s) ->
      Some (s.special_name, [ `Port ])
  | Ast.Comp_spec_internal_port p -> Some (p.internal_name, [ `Port ])
  | Ast.Comp_spec_sm_instance i -> Some (i.smi_name, [ `State_machine ])
  | Ast.Comp_spec_port_matching _ | Ast.Comp_spec_include _
  | Ast.Comp_spec_import_interface _ ->
      None

let check_component_member_redefs ~scope (comp : Ast.def_component) =
  duplicates ~scope component_definition comp.comp_members

(* ── Recursive TU traversal ───────────────────────────────────────── *)

let rec check_redefinitions ~scope members =
  let self = duplicates ~scope definition members in
  let nested =
    List.concat_map
      (fun ann ->
        let n = Ast.unannotate ann in
        match n.Ast.data with
        | Ast.Mod_def_module m ->
            let scope = scope ^ "." ^ m.module_name.data in
            check_redefinitions ~scope m.module_members
        | Ast.Mod_def_component c ->
            let scope = scope ^ "." ^ c.comp_name.data in
            check_component_member_redefs ~scope c
        | Ast.Mod_def_enum e -> check_enum_constant_redefs ~scope e
        | Ast.Mod_def_struct s -> check_struct_member_redefs ~scope s
        | _ -> [])
      members
  in
  self @ nested

(* ── Entry point ───────────────────────────────────────────────────── *)

let run ~scope members = check_redefinitions ~scope members
