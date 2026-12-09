open Check_env

(* The name spaces of a scope: the name groups, and in a component those of
   its dictionary specifiers and its state machine instances. The same name can
   be defined once in each. The port instances of a component are those of its
   port interface, in {!Check_comp}. *)
type space =
  [ Check_tu_env.group
  | `Command
  | `Event
  | `Param
  | `Telemetry
  | `Container
  | `Record
  | `State_machine_instance ]

let definition m : (Ast.ident Ast.node * space list) option =
  Option.map
    (fun (id, def) -> (id, (Check_tu_env.groups def :> space list)))
    (Check_tu_env.definition m)

(* The error at [loc] that [id] is defined again in [space], as fpp-check
   words it: a name of a dictionary or a state machine instance is a
   duplicate, and another name a redefinition. *)
let redefined ~scope loc id space first =
  let duplicate what =
    duplicate ~scope ~previous:"occurrence" loc
      (Fmt.str "duplicate %s '%s'" what id)
      first
  in
  match space with
  | `Command -> duplicate "command name"
  | `Event -> duplicate "event name"
  | `Param -> duplicate "parameter name"
  | `Telemetry -> duplicate "telemetry channel name"
  | `Container -> duplicate "container name"
  | `Record -> duplicate "record name"
  | `State_machine_instance -> duplicate "state machine instance name"
  | #Check_tu_env.group -> redefinition ~scope loc id first

(* The definitions [defs] that put a name twice in the same space, each with
   the location of the member that defines it. *)
let redefinitions ~scope defs =
  List.map
    (fun ((loc, ((id : Ast.ident Ast.node), _)), (_, space), (first, _)) ->
      redefined ~scope loc id.data space first)
    (repeats
       (fun (_, ((id : Ast.ident Ast.node), spaces)) ->
         List.map (fun space -> (id.data, space)) spaces)
       defs)

(* The definitions [definitions] of each of [members], at the member. *)
let located definitions members =
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      List.map (fun d -> (n.Ast.loc, d)) (definitions n.Ast.data))
    members

let check_enum_constant_redefs ~scope (e : Ast.def_enum) =
  redefinitions ~scope
    (List.map
       (fun ann ->
         let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
         let groups = Check_tu_env.groups (Enum_constant_def (e, c)) in
         (c.name.loc, (c.name, (groups :> space list))))
       e.constants)

let check_struct_member_redefs ~scope (s : Ast.def_struct) =
  duplicates ~scope ~previous:"member"
    (List.map
       (fun ann ->
         let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
         ( m.name.data,
           m.name.loc,
           Fmt.str "duplicate struct member '%s'" m.name.data ))
       s.members)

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
  | Ast.Spec_sm_instance i -> Some (i.name, [ `State_machine_instance ])
  | Ast.Spec_port_instance _ | Ast.Spec_internal_port _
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
  redefinitions ~scope (located component_definitions c.members)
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
      redefinitions ~scope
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
  redefinitions ~scope
    (located (fun m -> Option.to_list (definition m)) (own @ expansion))
  @ inner ~scope Option.some members

let run ~scope members = check_redefinitions ~scope members
