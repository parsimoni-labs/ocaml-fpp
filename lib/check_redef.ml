(** Redefinition detection for TU-level definitions.

    Detects duplicate declarations at each scope level: modules, components,
    enums, structs. This module is internal to the [fpp] library. *)

open Check_env

module Loc_set = Set.Make (struct
  type t = Ast.loc

  let compare = compare
end)

(* ── Scope-level duplicate checks ─────────────────────────────────── *)

(** The name spaces of a definition. The same name can be defined once in each.
*)
let definition = function
  | Ast.Def_abs_type t -> Some (t.name, [ `Type ])
  | Ast.Def_alias_type t -> Some (t.name, [ `Type ])
  | Ast.Def_array a -> Some (a.name, [ `Type ])
  | Ast.Def_struct s -> Some (s.name, [ `Type ])
  | Ast.Def_enum e -> Some (e.name, [ `Type; `Value ])
  | Ast.Def_constant c -> Some (c.name, [ `Value ])
  | Ast.Def_port p -> Some (p.name, [ `Port ])
  | Ast.Def_component c -> Some (c.name, [ `Type; `Value ])
  | Ast.Def_state_machine sm -> Some (sm.name, [ `Type; `Value ])
  | Ast.Def_component_instance i -> Some (i.name, [ `Instance ])
  | Ast.Def_topology t -> Some (t.name, [ `Instance ])
  | Ast.Def_interface i -> Some (i.name, [ `Interface ])
  | Ast.Def_module m ->
      Some (m.name, [ `Type; `Value; `Port; `Interface; `Instance ])
  | Ast.Def_system s -> Some (s.name, [ `System ])
  | Ast.Def_module_template _ | Ast.Spec_loc _ | Ast.Spec_include _
  | Ast.Spec_template_expand _ ->
      None

(** Names that [definitions] puts twice in the same space. *)
let duplicates ~scope definitions members =
  let seen = Hashtbl.create 16 in
  List.concat_map
    (fun ann ->
      List.filter_map
        (fun ((id : Ast.ident Ast.node), spaces) ->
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
              None)
        (definitions (Ast.unannotate ann).Ast.data))
    members

let check_enum_constant_redefs ~scope (e : Ast.def_enum) =
  let seen = Hashtbl.create 8 in
  let diags = ref [] in
  List.iter
    (fun ann ->
      let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
      let name = c.name.data in
      let loc = c.name.loc in
      match Hashtbl.find_opt seen name with
      | Some (prev_loc : Ast.loc) ->
          diags :=
            error ~sm_name:scope loc
              (Fmt.str
                 "duplicate enum constant '%s' (first defined at %s:%d:%d)" name
                 prev_loc.Ast.file prev_loc.line prev_loc.col)
            :: !diags
      | None -> Hashtbl.replace seen name loc)
    e.constants;
  List.rev !diags

let check_struct_member_redefs ~scope (s : Ast.def_struct) =
  let seen = Hashtbl.create 8 in
  let diags = ref [] in
  List.iter
    (fun ann ->
      let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
      let name = m.name.data in
      let loc = m.name.loc in
      match Hashtbl.find_opt seen name with
      | Some (prev_loc : Ast.loc) ->
          diags :=
            error ~sm_name:scope loc
              (Fmt.str
                 "duplicate struct member '%s' (first defined at %s:%d:%d)" name
                 prev_loc.Ast.file prev_loc.line prev_loc.col)
            :: !diags
      | None -> Hashtbl.replace seen name loc)
    s.members;
  List.rev !diags

let component_definition : Ast.component_member -> _ = function
  | Ast.Def_abs_type t -> Some (t.name, [ `Type ])
  | Ast.Def_alias_type t -> Some (t.name, [ `Type ])
  | Ast.Def_array a -> Some (a.name, [ `Type ])
  | Ast.Def_struct s -> Some (s.name, [ `Type ])
  | Ast.Def_enum e -> Some (e.name, [ `Type; `Value ])
  | Ast.Def_constant c -> Some (c.name, [ `Value ])
  | Ast.Def_state_machine sm -> Some (sm.name, [ `Type; `Value ])
  | Ast.Spec_command c -> Some (c.name, [ `Command ])
  | Ast.Spec_event e -> Some (e.name, [ `Event ])
  | Ast.Spec_param p -> Some (p.name, [ `Param ])
  | Ast.Spec_tlm_channel t -> Some (t.name, [ `Telemetry ])
  | Ast.Spec_container c -> Some (c.name, [ `Container ])
  | Ast.Spec_record r -> Some (r.name, [ `Record ])
  | Ast.Spec_port_instance (General g) -> Some (g.name, [ `Port ])
  | Ast.Spec_port_instance (Special s) -> Some (s.name, [ `Port ])
  | Ast.Spec_internal_port p -> Some (p.name, [ `Port ])
  | Ast.Spec_sm_instance i -> Some (i.name, [ `State_machine ])
  | Ast.Spec_port_matching _ | Ast.Spec_include _ | Ast.Spec_import_interface _
    ->
      None

(* A parameter [p] also defines the commands [P_PRM_SET] and [P_PRM_SAVE]. *)
let component_definitions : Ast.component_member -> _ = function
  | Ast.Spec_param p ->
      let name = String.uppercase_ascii p.name.data in
      (p.name, [ `Param ])
      :: List.map
           (fun suffix -> ({ p.name with data = name ^ suffix }, [ `Command ]))
           [ "_PRM_SET"; "_PRM_SAVE" ]
  | m -> Option.to_list (component_definition m)

let check_component_member_redefs ~scope (comp : Ast.def_component) =
  duplicates ~scope component_definitions comp.members

(* ── Recursive TU traversal ───────────────────────────────────────── *)

(* [acc] with the locations of the definitions of [members], those of nested
   modules included. *)
let rec template_members acc members =
  List.fold_left
    (fun acc ann ->
      let m = (Ast.unannotate ann).Ast.data in
      let acc =
        match definition m with
        | Some (id, _) -> Loc_set.add id.Ast.loc acc
        | None -> acc
      in
      match m with
      | Ast.Def_module d -> template_members acc d.members
      | _ -> acc)
    acc members

(* [acc] with the locations of the definitions in the module templates of
   [members]. The definitions of an expansion keep these locations. *)
let rec template_definitions acc members =
  List.fold_left
    (fun acc ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_module_template t -> template_members acc t.members
      | Ast.Def_module m -> template_definitions acc m.members
      | _ -> acc)
    acc members

(* As in fpp-check, the definitions of a scope come before those of its
   expansions, so a name that both define is redefined by the expansion. *)
let rec check_redefinitions ~expanded ~scope members =
  let from_expansion ann =
    match definition (Ast.unannotate ann).Ast.data with
    | Some (id, _) -> Loc_set.mem id.loc expanded
    | None -> false
  in
  let expansion, own = List.partition from_expansion members in
  let self =
    duplicates ~scope (fun m -> Option.to_list (definition m)) (own @ expansion)
  in
  let nested =
    List.concat_map
      (fun ann ->
        let n = Ast.unannotate ann in
        match n.Ast.data with
        | Ast.Def_module m ->
            let scope = scope ^ "." ^ m.name.data in
            check_redefinitions ~expanded ~scope m.members
        | Ast.Def_component c ->
            let scope = scope ^ "." ^ c.name.data in
            check_component_member_redefs ~scope c
        | Ast.Def_enum e -> check_enum_constant_redefs ~scope e
        | Ast.Def_struct s -> check_struct_member_redefs ~scope s
        | _ -> [])
      members
  in
  self @ nested

(* ── Entry point ───────────────────────────────────────────────────── *)

let run ~scope members =
  let expanded = template_definitions Loc_set.empty members in
  check_redefinitions ~expanded ~scope members
