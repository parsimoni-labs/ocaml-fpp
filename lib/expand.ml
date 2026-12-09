(* An expansion is replaced by the members of its template, or by its own
   member list, as if they were written where the expansion is. The members of
   the template keep their locations in it, expanded at the expansion. Their
   names are rewritten so that they resolve there as the spec resolves them
   inside the expansion: in the members of the expansion, then in the bound
   parameters, then where the template is defined. A name stays as written when
   it already resolves to the same definition where the members land, and
   becomes an absolute name otherwise. A constant parameter is a constant
   definition, as the spec's bound parameter definition is: its value is the
   argument, of the type of the parameter that it converts to, and it is in a
   module that no name of the model can qualify. A type or instance parameter
   becomes its argument. *)

open Ast

type group = Check_tu_env.group

let at = Check_tu_env.enter_path
let parent path = List.filteri (fun i _ -> i < List.length path - 1) path

(* The definition that [q] names at [path] in [g], with its qualified name. *)
let resolve_qi root path g q =
  Option.map
    (fun (s : Check_tu_env.symbol) -> (s.name, s))
    (Check_tu_env.symbol g (at root path) q)

(* The path of the scope that defines what [name] names at [path] in [g], with
   the definition. *)
let resolve root path g name =
  Option.map
    (fun (n, s) -> (parent n, s))
    (resolve_qi root path g (Unqualified (node dummy_loc name)))

(* What the first identifier of a use becomes. A bound type or instance
   parameter becomes its argument, a type name or a qualified identifier; a
   bound constant parameter becomes the path of its definition. *)
type action =
  | Keep
  | Path of string list
  | Type_name of type_name node
  | Qual of qual_ident node

(* A renamer: the action on the first identifier of a use, at a path inside the
   members being renamed. *)
type renamer = string list -> group -> ident node -> action

(* The absolute name [p], at [loc], as an expression. *)
let abs_expr loc p = expr_of_qual_ident (qual_ident_of_path loc p)

let rec qi (r : renamer) inner g (q : qual_ident node) =
  let data =
    match q.data with
    | Unqualified id -> (
        match r inner g id with
        | Path p -> qual_ident_of_path id.loc p
        | Qual q -> q.data
        | Keep | Type_name _ -> q.data)
    | Absolute _ -> q.data
    | Qualified (q', id) -> Qualified (qi r inner g q', id)
  in
  { q with data }

(* Two instance parameters bound to one instance name it once: of the members
   [renamed] of a topology, those whose instance a renaming makes one that an
   earlier member names. *)
let distinct_instances members renamed =
  let instance (m : topology_member node) =
    match m.data with
    | Comp_instance c -> [ string_of_qual_ident c.instance.data ]
    | _ -> []
  in
  List.filter_map
    (function
      | Ok (_, renamed) -> Some renamed
      | Error (((_, m, _), ((_, m', _) as renamed)), _, _) ->
          if instance m = instance m' then Some renamed else None)
    (Check_env.first_or_repeat
       (fun (_, (_, m', _)) -> instance m')
       (List.combine members renamed))

(* The mapper that renames the uses of names with [r], at the path [inner]
   inside the members being renamed. Templates and expansions are renamed
   where they are expanded. *)
let rec mapper (r : renamer) inner =
  {
    default_mapper with
    expr =
      (fun m e ->
        match e.data with
        | Ident id -> (
            match r inner `Value id with
            | Path p -> { e with data = abs_expr id.loc p }
            | Keep | Type_name _ | Qual _ -> e)
        | _ -> default_mapper.expr m e);
    type_name =
      (fun m t ->
        match t.data with
        | Qual ({ data = Unqualified id; _ } as q) -> (
            match r inner `Type id with
            | Type_name a -> a
            | Path p ->
                {
                  t with
                  data = Qual { q with data = qual_ident_of_path id.loc p };
                }
            | Keep | Qual _ -> t)
        | _ -> default_mapper.type_name m t);
    qual_ident = (fun _ g q -> qi r inner g q);
    enter = (fun _ s -> mapper r (inner @ [ scope_name s ]));
    module_member =
      (fun m -> function
        | (Def_module_template _ | Spec_loc _ | Spec_template_expand _) as d ->
            d
        | Def_topology t as d -> (
            match default_mapper.module_member m d with
            | Def_topology t' ->
                Def_topology
                  { t' with members = distinct_instances t.members t'.members }
            | d' -> d')
        | d -> default_mapper.module_member m d);
  }

let expr r inner e =
  let m = mapper r inner in
  m.expr m e

let type_name r inner t =
  let m = mapper r inner in
  m.type_name m t

let members r inner ms =
  let m = mapper r inner in
  map_members m (m.module_member m) ms

type expansion = {
  at : string list; (* The module of the expansion. *)
  def_at : string list; (* The module of the template. *)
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
  let local = Check_tu_env.build_tu_env x.body in
  let arg = argument full x in
  fun inner g id ->
    match resolve local inner g id.data with
    | Some (p, _) -> place ~plain:(plain full x inner g id) id (Some (x.at @ p))
    | None -> (
        match
          List.find_opt (fun (g', n, _) -> g = g' && n = id.data) x.params
        with
        | Some (_, _, Type_name t) -> Type_name (type_name arg inner t)
        | Some (_, _, Qual q) -> Qual (qi arg inner `Instance q)
        | Some (_, _, ((Keep | Path _) as a)) -> a
        | None ->
            place ~plain:(plain full x inner g id) id
              (Option.map fst (resolve full x.def_at g id.data)))

(* The renamer that makes each name absolute, resolved at [path]. *)
let absolutely full path : renamer =
 fun _ g id ->
  match resolve full path g id.data with
  | Some (p, _) -> Path (p @ [ id.data ])
  | None -> Keep

let absolute full path e = expr (absolutely full path) [] e

(* The scope of the module [path], for diagnostics. *)
let diagnostic_scope path = List.map (fun m -> (`Module, m)) path

let param_kind : template_param -> _ = function
  | Constant_param p -> ("constant", p.name)
  | Instance_param p -> ("instance", p.name)
  | Type_param n -> ("type", n)

let arg_kind : template_arg -> _ = function
  | Constant_arg _ -> "constant"
  | Instance_arg _ -> "instance"
  | Type_arg _ -> "type"

(* The name of the module of the constant parameter definitions of the
   expansion at [loc]: it is no identifier, so no name of the model is
   qualified by it, and it differs from that of any other expansion. *)
let parameters_module loc = Fmt.str "expand@%a" pp_loc loc

(* The action on a parameter of the expansion at [loc], in the module [site],
   and for a constant parameter the constant definition that it names, with
   its argument evaluated there. *)
let binding full ~loc ~def_at ~site (p : template_param node)
    (a : template_arg node) =
  match (p.data, a.data) with
  | Constant_param p, Constant_arg e ->
      let value = absolute full site e in
      let type_ = Some (type_name (absolutely full def_at) [] p.type_) in
      Some
        ( ( `Value,
            p.name.data,
            Path (site @ [ parameters_module loc; p.name.data ]) ),
          Some
            (node p.name.loc
               (Def_constant { name = p.name; value; type_; dictionary = false }))
        )
  | Type_param n, Type_arg t -> Some ((`Type, n.data, Type_name t), None)
  | Instance_param p, Instance_arg q ->
      Some ((`Instance, p.name.data, Qual q), None)
  | _ -> None

(* The errors of the arguments [args] of an expansion at [loc] of [t]. *)
let check_args ~scope loc (t : def_module_template) args =
  let n = List.length t.params and m = List.length args in
  if n <> m then
    [
      Check_env.errorf ~scope loc "expected %d template argument%s, got %d" n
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
               Check_env.errorf ~scope a.loc
                 "invalid argument for template parameter '%s': expected a %s \
                  argument, got a %s argument"
                 name.data kind (arg_kind a.data);
             ])
         t.params args)

let errorf = Check_env.errorf

(* The errors of the members [ms] that may not appear in a template, or in the
   member list of an expansion. *)
let rec forbidden ~scope context ms =
  List.concat_map
    (fun (_, (m : module_member node), _) ->
      let err fmt =
        Fmt.kstr (fun msg -> [ errorf ~scope m.loc "%s" msg ]) fmt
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
  List.concat_map
    (fun (_, (p : template_param node), _) ->
      match p.data with
      | Instance_param { interface; _ } ->
          Check_tu_env.check_symbol_as Interface ~scope
            (Check_tu_env.enter_path full at)
            interface
      | Constant_param _ | Type_param _ -> [])
    t.params

(* The templates of [ms], with the path of their module. *)
let templates ms =
  List.filter_map
    (fun (path, (_, (m : module_member node), _)) ->
      match m.data with Def_module_template t -> Some (path, t) | _ -> None)
    (in_modules ms)

let check_template full (at, (t : def_module_template)) =
  let scope = diagnostic_scope at in
  forbidden ~scope `Template t.members @ check_params full ~scope ~at t

(* The errors of the ports that the members [ms] of an expansion use through
   an instance parameter, which must be ports of its interface. *)
let check_param_ports ~scope local params ms =
  let endpoint inner (pid : port_instance_id node) =
    match pid.data.component.data with
    | Unqualified id when Option.is_none (resolve local inner `Instance id.data)
      -> (
        match List.assoc_opt id.data params with
        | Some ((iface : qual_ident node), ports)
          when not (List.mem pid.data.port.data ports) ->
            [
              errorf ~scope pid.data.port.loc
                "'%s' is not a port instance of interface '%s'"
                pid.data.port.data
                (string_of_qual_ident iface.data);
            ]
        | _ -> [])
    | _ -> []
  in
  let topology_member inner (_, (m : topology_member node), _) =
    match m.data with
    | Connection_graph (Direct d) ->
        List.concat_map
          (fun (_, (c : connection node), _) ->
            endpoint inner c.data.from_port @ endpoint inner c.data.to_port)
          d.graph_connections
    | Port p -> endpoint inner p.port
    | _ -> []
  in
  List.concat_map
    (fun (inner, (_, (m : module_member node), _)) ->
      match m.data with
      | Def_topology t -> List.concat_map (topology_member inner) t.members
      | _ -> [])
    (in_modules ms)

let param_group : template_param -> group = function
  | Constant_param _ -> `Value
  | Instance_param _ -> `Instance
  | Type_param _ -> `Type

(* The location of the value of an argument. *)
let arg_loc : template_arg -> loc = function
  | Constant_arg e -> e.loc
  | Instance_arg qi -> qi.loc
  | Type_arg t -> t.loc

(* The name of the parameter of [pair] in its name group. *)
let param_key ((p : template_param node), _) =
  [ (param_group p.data, (snd (param_kind p.data)).data) ]

(* The parameters of [pairs] that are bound: the first of those that share a
   name in a name group. *)
let bound pairs =
  let repeated =
    List.map (fun (x, _, _) -> x) (Check_env.repeats param_key pairs)
  in
  List.filter (fun x -> not (List.memq x repeated)) pairs

(* The errors of parameters that share a name in a name group, at the value of
   the argument, or with a definition of the members of the expansion. *)
let check_param_names ~scope local pairs =
  List.map
    (fun ((p, (a : template_arg node)), _, (_, (first : template_arg node))) ->
      Check_env.redefinition ~scope (arg_loc a.data)
        (snd (param_kind p.data)).data (arg_loc first.data))
    (Check_env.repeats param_key pairs)
  @ List.concat_map
      (fun ((p : template_param node), _) ->
        let g = param_group p.data and _, name = param_kind p.data in
        match resolve local [] g name.data with
        | Some (_, e) ->
            [
              errorf ~scope p.loc
                "template parameter '%s' conflicts with a definition in the \
                 template body (at %a)"
                name.data Ast.pp_loc e.loc;
            ]
        | None -> [])
      pairs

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
  loc : loc; (* The location of the expansion. *)
  site : string list;
  template_at : string list;
  pairs : (template_param node * template_arg node) list;
  members : module_member node annotated list;
}

type argument =
  | Instance of {
      scope : Check_env.scope;
      name : string;
      interface : qual_ident node;
      instance : qual_ident node;
    }
  | Type of type_name node

(* The checks of an expansion [p] once the model [full] is known, and the
   arguments that are checked once it is expanded. *)
let check_expansion full p =
  let scope = diagnostic_scope p.site in
  let local = Check_tu_env.build_tu_env p.members in
  let instance_params =
    List.filter_map
      (fun ((param : template_param node), (a : template_arg node)) ->
        match (param.data, a.data) with
        | Instance_param { name; interface }, Instance_arg _ ->
            let ports =
              List.map
                (fun (_, (_, (n : spec_port_instance node), _)) ->
                  (port_instance_name n.data).data)
                (Check_tu_env.interface_ports (at full p.template_at)
                   interface.data)
            in
            Some (name.data, (interface, ports))
        | _ -> None)
      p.pairs
  in
  let arguments =
    List.filter_map
      (fun ((param : template_param node), (a : template_arg node)) ->
        match (param.data, a.data) with
        | Instance_param { name; interface }, Instance_arg q ->
            Some
              (Instance
                 {
                   scope;
                   name = name.data;
                   interface =
                     qi (absolutely full p.template_at) [] `Interface interface;
                   instance = qi (absolutely full p.site) [] `Instance q;
                 })
        | Type_param _, Type_arg t -> Some (Type t)
        | _ -> None)
      p.pairs
  in
  ( check_param_names ~scope local p.pairs
    @ check_param_ports ~scope local instance_params p.members,
    arguments )

(* The members [ms] of a template, copied into the expansion at [at]. *)
let copy ~at ms =
  let m =
    {
      default_mapper with
      location = (fun l -> { l with expanded_at = Some at });
    }
  in
  map_members m (m.module_member m) ms

(* The members that the expansion [e] at [path] stands for, before renaming;
   [queue] records what to rename them with, and [report] its errors. *)
let splice source queue report path (m : module_member node)
    (e : spec_template_expand) =
  let scope = diagnostic_scope path in
  Option.iter (fun ms -> report (forbidden ~scope `Expansion ms)) e.members;
  match resolve_qi source path `Template e.template.data with
  | Some (p, { def = Template_def t; _ }) -> (
      match check_args ~scope m.loc t e.args with
      | [] ->
          let members =
            match e.members with
            | Some ms -> ms
            | None -> copy ~at:m.loc t.members
          in
          Queue.add
            (Some
               {
                 loc = m.loc;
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
          errorf ~scope e.template.loc "undefined template '%s'"
            (string_of_qual_ident e.template.data);
        ];
      []

let run (tu : translation_unit) =
  let source = Check_tu_env.build_tu_env tu.tu_members in
  let pending = Queue.create () and diags = ref [] in
  let report ds = diags := List.rev_append ds !diags in
  let spliced = walk (splice source pending report) [] tu.tu_members in
  let full = Check_tu_env.build_tu_env spliced in
  report (List.concat_map (check_template full) (templates tu.tu_members));
  let arguments = ref [] in
  let second _ _ _ =
    match Queue.take pending with
    | None -> []
    | Some p ->
        let ds, args = check_expansion full p in
        report ds;
        arguments := List.rev_append args !arguments;
        let params, constants =
          List.split
            (List.filter_map
               (fun (param, a) ->
                 binding full ~loc:p.loc ~def_at:p.template_at ~site:p.site
                   param a)
               (bound p.pairs))
        in
        let x =
          { at = p.site; def_at = p.template_at; params; body = p.members }
        in
        let parameters =
          match List.filter_map Fun.id constants with
          | [] -> []
          | cs ->
              let name = node p.loc (parameters_module p.loc) in
              let members = List.map (fun c -> ([], c, [])) cs in
              [ ([], node p.loc (Def_module { name; members }), []) ]
        in
        parameters @ members (body full x) [] p.members
  in
  let tu_members = Check_tu_env.merge_modules (walk second [] tu.tu_members) in
  ({ tu_members }, List.rev !diags, List.rev !arguments)
