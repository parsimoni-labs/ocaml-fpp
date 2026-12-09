open Check_env

(* The name spaces of a scope: the name groups, and in a component those of
   its specifiers. The same name can be defined once in each. *)
type space =
  [ Check_tu_env.group
  | `Command
  | `Event
  | `Param
  | `Telemetry
  | `Container
  | `Record
  | `Port_instance
  | `State_machine_instance ]

let definition m : (Ast.ident Ast.node * space list) option =
  Option.map
    (fun (id, def) -> (id, (Check_tu_env.groups def :> space list)))
    (Check_tu_env.definition m)

(* As fpp-check words it: a name of a dictionary or a port instance of a
   component is a duplicate, and another name a redefinition. *)
let redefinition id = function
  | `Command -> Fmt.str "duplicate command name '%s'" id
  | `Event -> Fmt.str "duplicate event name '%s'" id
  | `Param -> Fmt.str "duplicate parameter name '%s'" id
  | `Telemetry -> Fmt.str "duplicate telemetry channel name '%s'" id
  | `Container -> Fmt.str "duplicate container name '%s'" id
  | `Record -> Fmt.str "duplicate record name '%s'" id
  | `Port_instance -> Fmt.str "duplicate port instance '%s'" id
  | `State_machine_instance ->
      Fmt.str "duplicate state machine instance name '%s'" id
  | #Check_tu_env.group -> Fmt.str "redefinition of symbol '%s'" id

(* The definitions [defs] that put a name twice in the same space, each with
   the location of the member that defines it. *)
let duplicates ~scope defs =
  let seen = Hashtbl.create 16 in
  List.filter_map
    (fun (loc, ((id : Ast.ident Ast.node), spaces)) ->
      let key space = (id.data, space) in
      let previous =
        List.find_map
          (fun s ->
            Option.map (fun l -> (s, l)) (Hashtbl.find_opt seen (key s)))
          spaces
      in
      match previous with
      | Some (space, (prev : Ast.loc)) ->
          Some
            (errorf ~scope loc "%s (previous definition at %a)"
               (redefinition id.data space)
               Ast.pp_loc prev)
      | None ->
          List.iter (fun s -> Hashtbl.replace seen (key s) loc) spaces;
          None)
    defs

(* The definitions [definitions] of each of [members], at the member. *)
let located definitions members =
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      List.map (fun d -> (n.Ast.loc, d)) (definitions n.Ast.data))
    members

let check_enum_constant_redefs ~scope (e : Ast.def_enum) =
  duplicates ~scope
    (List.map
       (fun ann ->
         let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
         let groups = Check_tu_env.groups (Enum_constant_def (e, c)) in
         (c.name.loc, (c.name, (groups :> space list))))
       e.constants)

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
            error ~scope loc
              (Fmt.str "duplicate struct member '%s' (first defined at %a)" name
                 Ast.pp_loc prev_loc)
            :: !diags
      | None -> Hashtbl.replace seen name loc)
    s.members;
  List.rev !diags

let component_definition : Ast.component_member -> _ = function
  | ( Ast.Def_abs_type _ | Ast.Def_alias_type _ | Ast.Def_array _
    | Ast.Def_struct _ | Ast.Def_enum _ | Ast.Def_constant _
    | Ast.Def_state_machine _ ) as m ->
      Option.bind (Check_tu_env.component_def m) definition
  | Ast.Spec_command c -> Some (c.name, [ `Command ])
  | Ast.Spec_event e -> Some (e.name, [ `Event ])
  | Ast.Spec_param p -> Some (p.name, [ `Param ])
  | Ast.Spec_tlm_channel t -> Some (t.name, [ `Telemetry ])
  | Ast.Spec_container c -> Some (c.name, [ `Container ])
  | Ast.Spec_record r -> Some (r.name, [ `Record ])
  | Ast.Spec_port_instance (General g) -> Some (g.name, [ `Port_instance ])
  | Ast.Spec_port_instance (Special s) -> Some (s.name, [ `Port_instance ])
  | Ast.Spec_internal_port p -> Some (p.name, [ `Port_instance ])
  | Ast.Spec_sm_instance i -> Some (i.name, [ `State_machine_instance ])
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

(* The redefinitions in the definitions of the scope [m] at [loc]. *)
let rec nested ~scope ~loc : Ast.module_member -> _ = function
  | Ast.Def_module m ->
      check_redefinitions ~scope:(scope @ [ (`Module, m.name.data) ]) m.members
  | Ast.Def_component c ->
      component ~scope:(scope @ [ (`Component, c.name.data) ]) c
  | Ast.Def_state_machine sm ->
      state_machine ~scope:(scope @ [ (`State_machine, sm.name.data) ]) ~loc sm
  | Ast.Def_enum e -> check_enum_constant_redefs ~scope e
  | Ast.Def_struct s -> check_struct_member_redefs ~scope s
  | _ -> []

(* The redefinitions of the definitions [to_module] of [members], and in
   those definitions. *)
and inner :
    'a.
    scope:scope ->
    ('a -> Ast.module_member option) ->
    'a Ast.node Ast.annotated list ->
    diagnostic list =
 fun ~scope to_module members ->
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      Check_tu_env.opt (nested ~scope ~loc:n.Ast.loc) (to_module n.Ast.data))
    members

and component ~scope (c : Ast.def_component) =
  duplicates ~scope (located component_definitions c.members)
  @ inner ~scope Check_tu_env.component_def c.members

(* A state machine with a body defines the enum of its states first. *)
and state_machine ~scope ~loc (sm : Ast.def_state_machine) =
  match sm.members with
  | None -> []
  | Some members ->
      let state = definition (Ast.Def_enum (Check_tu_env.state_enum sm)) in
      let definitions m =
        Option.to_list
          (Option.bind (Check_tu_env.state_machine_def m) definition)
      in
      duplicates ~scope
        (Option.to_list (Option.map (fun d -> (loc, d)) state)
        @ located definitions members)
      @ inner ~scope Check_tu_env.state_machine_def members

(* As in fpp-check, the definitions of a scope come before those of its
   expansions, so a name that both define is redefined by the expansion. *)
and check_redefinitions ~scope members =
  let from_expansion ann =
    match definition (Ast.unannotate ann).Ast.data with
    | Some (id, _) -> Option.is_some id.loc.expanded_at
    | None -> false
  in
  let expansion, own = List.partition from_expansion members in
  duplicates ~scope
    (located (fun m -> Option.to_list (definition m)) (own @ expansion))
  @ inner ~scope Option.some members

let run ~scope members = check_redefinitions ~scope members
