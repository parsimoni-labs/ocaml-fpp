(** Expression and spec_loc validation for TU-level definitions.

    Validates constant expressions, array/enum/struct defaults, and spec_loc
    paths across the translation unit. This module is internal to the [fpp]
    library. *)

open Check_env
open Check_tu_env

(* ── Scopes ────────────────────────────────────────────────────────── *)

(* The scope that [member] opens, its name and its definitions: a module, a
   component or a state machine. *)
let sub_scope : Ast.module_member -> _ = function
  | Ast.Def_module m -> Some (m.name, m.members)
  | Ast.Def_component c -> Some (c.name, defs component_def c.members)
  | Ast.Def_state_machine { name; members = Some ms; _ } ->
      Some (name, defs state_machine_def ms)
  | _ -> None

(* [in_scopes f ~scope tu_env members] is [f] applied to [members] and to the
   definitions of each scope nested in them, in the environment of that
   scope. *)
let rec in_scopes f ~scope tu_env members =
  f ~scope tu_env members
  @ List.concat_map
      (fun ann ->
        match sub_scope (Ast.unannotate ann).Ast.data with
        | Some ((id : Ast.ident Ast.node), members) ->
            in_scopes f
              ~scope:(scope ^ "." ^ id.data)
              (enter_module tu_env id.data)
              members
        | None -> [])
      members

(* ── Expression checks for constant definitions ────────────────────── *)

let check_constant_exprs ~scope tu_env members =
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      match n.Ast.data with
      | Ast.Def_constant c ->
          check_array_expr ~scope tu_env c.value
          @ check_struct_expr_dupes ~scope c.value
      | Ast.Def_array a -> (
          match a.default with
          | Some e ->
              check_expr ~scope tu_env e @ check_struct_expr_dupes ~scope e
          | None -> [])
      | Ast.Def_enum e -> (
          List.concat_map
            (fun ann ->
              let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
              match c.value with
              | Some e -> check_expr ~scope tu_env e
              | None -> [])
            e.constants
          @
          match e.default with
          | Some e -> check_expr ~scope tu_env e
          | None -> [])
      | Ast.Def_struct s -> (
          match s.default with
          | Some e ->
              check_expr ~scope tu_env e @ check_struct_expr_dupes ~scope e
          | None -> [])
      | _ -> [])
    members

(* ── Undefined constant reference checks ──────────────────────────── *)

(* Whether [qi] names a symbol or the constant of an enum, or a prefix of it a
   constant whose value has the members that the rest selects. *)
let any_prefix_resolves tu_env qi =
  let enum_constant q (id : Ast.ident Ast.node) =
    match find tu_env (fun env -> env.types) q with
    | Some (_, Enum_def e) ->
        Some
          (List.exists
             (fun ann ->
               let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
               c.name.data = id.data)
             e.constants)
    | _ -> None
  in
  let rec prefix = function
    | Ast.Unqualified _ | Ast.Absolute _ -> false
    | Ast.Qualified (q, id) -> (
        match enum_constant q.data id with
        | Some found -> found
        | None -> (
            match resolve_symbol ~want:[ Constant ] tu_env q.data with
            | Some (Constant, _) -> true
            | _ -> prefix q.data))
  in
  Option.is_some (resolve_symbol tu_env qi) || prefix qi

(* The first name of [qi] that is not defined, as fpp-check reports it. *)
let rec undefined_at ~root_env tu_env = function
  | Ast.Qualified (q, id) ->
      if
        Option.is_some (resolve_symbol tu_env q.data)
        || Option.is_some (resolve_symbol root_env q.data)
      then id.loc
      else undefined_at ~root_env tu_env q.data
  | Ast.Unqualified (id : Ast.ident Ast.node) | Ast.Absolute id -> id.loc

let undefined_qualified ~scope ~root_env tu_env qi =
  if any_prefix_resolves tu_env qi || any_prefix_resolves root_env qi then []
  else
    let dot = if Ast.is_absolute qi then "." else "" in
    [
      errorf ~sm_name:scope
        (undefined_at ~root_env tu_env qi)
        "undefined symbol '%s%s'" dot
        (Ast.string_of_qual_ident qi);
    ]

let check_undef_constant_refs ~scope ~root_env tu_env ~extra
    (e : Ast.expr Ast.node) =
  let rec walk (e : Ast.expr Ast.node) =
    match e.data with
    | Ast.Ident id ->
        if
          Option.is_none (SMap.find_opt id.data tu_env.constants)
          && Option.is_none (resolve_symbol tu_env (Ast.Unqualified id))
          && Option.is_none (resolve_symbol root_env (Ast.Unqualified id))
          && not (SSet.mem id.data extra)
        then
          [
            error ~sm_name:scope id.loc
              (Fmt.str "undefined symbol '%s'" id.data);
          ]
        else []
    | Ast.Absolute_ident id ->
        if Option.is_none (resolve_symbol tu_env (Ast.Absolute id)) then
          [
            error ~sm_name:scope id.loc
              (Fmt.str "undefined symbol '.%s'" id.data);
          ]
        else []
    | Ast.Dot (_, _) -> (
        match Ast.qual_ident_of_expr e with
        | Some qi -> undefined_qualified ~scope ~root_env tu_env qi
        | None ->
            let inner = match e.data with Ast.Dot (i, _) -> i | _ -> e in
            walk inner)
    | Ast.Paren inner -> walk inner
    | Ast.Unop (_, inner) -> walk inner
    | Ast.Binop (l, _, r) -> walk l @ walk r
    | Ast.Array es -> List.concat_map walk es
    | Ast.Struct ms ->
        List.concat_map
          (fun (m : Ast.struct_member Ast.node) -> walk m.data.value)
          ms
    | Ast.Subscript (a, i) -> walk a @ walk i
    | _ -> []
  in
  walk e

let rec check_undef_constants ~scope ~root_env tu_env members =
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      match n.Ast.data with
      | Ast.Def_constant c ->
          check_undef_constant_refs ~scope ~root_env tu_env ~extra:SSet.empty
            c.value
      | Ast.Def_enum e ->
          let known = ref SSet.empty in
          List.concat_map
            (fun ann ->
              let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
              let diags =
                match c.value with
                | Some expr ->
                    check_undef_constant_refs ~scope ~root_env tu_env
                      ~extra:!known expr
                | None -> []
              in
              known := SSet.add c.name.data !known;
              diags)
            e.constants
      | Ast.Def_module m ->
          let sub = enter_module tu_env m.name.data in
          check_undef_constants
            ~scope:(scope ^ "." ^ m.name.data)
            ~root_env sub m.members
      | _ -> [])
    members

(* ── Dictionary annotation checks ─────────────────────────────────── *)

(* Whether each type and constant definition of a module, by the location of
   its name, is a dictionary definition: fpp-check matches the location
   specifiers of these definitions only. *)
let module_dictionary_flags members =
  let flags = Hashtbl.create 16 in
  let rec go members =
    List.iter
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_abs_type t -> Hashtbl.replace flags t.name.loc false
        | Ast.Def_alias_type t -> Hashtbl.replace flags t.name.loc t.dictionary
        | Ast.Def_array a -> Hashtbl.replace flags a.name.loc a.dictionary
        | Ast.Def_struct s -> Hashtbl.replace flags s.name.loc s.dictionary
        | Ast.Def_enum e -> Hashtbl.replace flags e.name.loc e.dictionary
        | Ast.Def_constant c -> Hashtbl.replace flags c.name.loc c.dictionary
        | Ast.Def_module m -> go m.members
        | Ast.Def_module_template t -> go t.members
        | _ -> ())
      members
  in
  go members;
  flags

(* ── spec_loc validation ───────────────────────────────────────────── *)

(* The definition that [qi] names among [members], as [name] gives the name
   of a member that is one. *)
let rec def_loc name members (qi : Ast.qual_ident) =
  let find f =
    List.find_map (fun ann -> f (Ast.unannotate ann).Ast.data) members
  in
  match qi with
  | Ast.Unqualified id | Ast.Absolute id ->
      find (fun m ->
          match name m with
          | Some (n : Ast.ident Ast.node) when n.data = id.data -> Some n.loc
          | _ -> None)
  | Ast.Qualified (q, id) ->
      let inner = Ast.Unqualified id in
      let rec modules = function
        | Ast.Unqualified m | Ast.Absolute m -> [ m.Ast.data ]
        | Ast.Qualified (q, m) -> modules q.data @ [ m.data ]
      in
      let rec go members = function
        | [] -> def_loc name members inner
        | m :: rest ->
            List.find_map
              (fun ann ->
                match (Ast.unannotate ann).Ast.data with
                | Ast.Def_module d when d.name.data = m -> go d.members rest
                | _ -> None)
              members
      in
      go members (modules q.data)

(* The file that the path of [sl] names: relative to the file of [sl]. *)
let specified (sl : Ast.spec_loc) =
  let path = sl.path.data in
  Path.normalize
    (if Filename.is_relative path then
       Filename.concat (Filename.dirname sl.path.loc.file) path
     else path)

(* The path of [sl] names the file that holds [def], or the expansion that
   [def] is in. *)
let check_path ~scope (def : Ast.loc) (sl : Ast.spec_loc) =
  let actual = Ast.tu_loc def in
  if specified sl <> Path.normalize actual.file then
    [
      error ~sm_name:scope sl.path.loc
        (Fmt.str
           "location path '%s' does not name the file of the definition at %a"
           sl.path.data Ast.pp_loc actual);
    ]
  else []

(* The absolute name of [qi], named in the module [path]. *)
let in_module path (qi : Ast.qual_ident Ast.node) =
  if Ast.is_absolute qi.data then qi.data
  else
    match List.map (Ast.node qi.loc) path @ Ast.list_of_qual_ident qi.data with
    | [] -> qi.data
    | first :: rest ->
        List.fold_left
          (fun q id -> Ast.Qualified (Ast.node qi.loc q, id))
          (Ast.Absolute first) rest

(* The kinds of the definitions that a location specifier of [kind] names. *)
let located_kinds : Ast.loc_spec_kind -> symbol_kind list = function
  | Type | Dictionary_type -> [ Type ]
  | Constant | Dictionary_constant -> [ Constant ]
  | Component -> [ Component ]
  | Component_instance | Topology -> [ Instance; Topology ]
  | Interface -> [ Interface ]
  | Port -> [ Port ]
  | State_machine -> [ State_machine ]
  | System | Template -> []

let is_dictionary : Ast.loc_spec_kind -> bool = function
  | Dictionary_type | Dictionary_constant -> true
  | _ -> false

(* The kind of the definitions that a specifier of [kind] locates. *)
let located : Ast.loc_spec_kind -> Ast.loc_spec_kind = function
  | Dictionary_type -> Type
  | Dictionary_constant -> Constant
  | kind -> kind

(* As in the spec, a location specifier in the module [path] names a
   definition of that module, of its kind: its name is not resolved in the
   enclosing modules. The specifiers of a name agree on its path and on
   whether it is a dictionary definition, which [seen] checks against the
   first one; the definition, if this translation unit holds it, is checked at
   the first one, against [flags] for a dictionary definition. *)
let check_spec_loc ~scope ~seen ~flags ~path ~root ~loc tu_env
    (sl : Ast.spec_loc) =
  let name = Ast.string_of_qual_ident sl.name.data in
  let qi = in_module path sl.name in
  let key = (located sl.kind, Ast.string_of_qual_ident qi) in
  let misuse fmt = [ error ~sm_name:scope loc (Fmt.str fmt name) ] in
  match Hashtbl.find_opt seen key with
  | Some (first : Ast.spec_loc) ->
      if specified first <> specified sl then
        [
          error ~sm_name:scope sl.path.loc
            (Fmt.str "inconsistent location path '%s' (also located at '%s')"
               sl.path.data first.path.data);
        ]
      else if is_dictionary first.kind <> is_dictionary sl.kind then
        misuse
          "inconsistent location specifiers of '%s': one specifies dictionary \
           and one does not"
      else []
  | None -> (
      Hashtbl.add seen key sl;
      let def =
        match sl.kind with
        | Ast.Template ->
            def_loc
              (function Ast.Def_module_template t -> Some t.name | _ -> None)
              root qi
        | Ast.System ->
            def_loc
              (function Ast.Def_system s -> Some s.name | _ -> None)
              root qi
        | kind -> (
            let want = located_kinds kind in
            match symbol ~want tu_env qi with
            | Some s when List.mem s.kind want -> Some s.loc
            | _ -> None)
      in
      match def with
      | None -> []
      | Some def -> (
          match
            (check_path ~scope def sl, Hashtbl.find_opt flags def, sl.kind)
          with
          | (_ :: _ as errs), _, _ -> errs
          | [], Some false, Ast.Dictionary_type ->
              misuse
                "locate dictionary type '%s' does not match a dictionary \
                 definition"
          | [], Some false, Ast.Dictionary_constant ->
              misuse
                "locate dictionary constant '%s' does not match a dictionary \
                 definition"
          | [], Some true, Ast.Type ->
              misuse
                "type '%s' is a dictionary type; use 'locate dictionary type'"
          | [], Some true, Ast.Constant ->
              misuse
                "constant '%s' is a dictionary constant; use 'locate \
                 dictionary constant'"
          | [], _, _ -> []))

(* Location specifiers in a template body resolve where the template is
   defined. *)
let check_spec_locs ~scope tu_env root =
  let seen = Hashtbl.create 16 in
  let flags = module_dictionary_flags root in
  let rec go ~scope ~path tu_env members =
    List.concat_map
      (fun ann ->
        let n = Ast.unannotate ann in
        match n.Ast.data with
        | Ast.Spec_loc sl ->
            check_spec_loc ~scope ~seen ~flags ~path ~root ~loc:n.loc tu_env sl
        | Ast.Def_module m ->
            go
              ~scope:(scope ^ "." ^ m.name.data)
              ~path:(path @ [ m.name.data ])
              (enter_module tu_env m.name.data)
              m.members
        | Ast.Def_module_template t -> go ~scope ~path tu_env t.members
        | _ -> [])
      members
  in
  go ~scope ~path:[] tu_env root

(* ── Shared validation helpers ────────────────────────────────────── *)

let check_type_string_size ~scope tu_env (type_node : Ast.type_name Ast.node) =
  match type_node.data with
  | Ast.String (Some sz) -> (
      let v, d = eval_expr ~scope tu_env sz in
      d
      @
      match v with
      | Int n when n < 0 ->
          [ error ~sm_name:scope sz.loc "string size must be non-negative" ]
      | Int n when n > 0x7FFFFFFF ->
          [ error ~sm_name:scope sz.loc "string size too large" ]
      | String _ ->
          [
            error ~sm_name:scope sz.loc
              "string size must be a numeric expression";
          ]
      | _ -> [])
  | _ -> []

let check_format_against_type ~scope tu_env fmt_opt type_node =
  match fmt_opt with
  | None -> []
  | Some fmt -> check_format ~scope tu_env fmt [ type_node ]

(* ── Array definition checks ──────────────────────────────────────── *)

let check_array_default ~scope tu_env (a : Ast.def_array) size_val =
  match a.default with
  | None -> []
  | Some def -> (
      let dv, _ = eval_expr ~scope tu_env def in
      let elt_is_string =
        match a.elt_type.data with Ast.String _ -> true | _ -> false
      in
      let type_diags =
        match dv with
        | String _ when not elt_is_string ->
            [
              error ~sm_name:scope def.loc
                (Fmt.str
                   "array '%s' default must be an array expression, got string"
                   a.name.data);
            ]
        | _ -> []
      in
      let size_diags =
        match (size_val, def.data) with
        | Int expected_size, Ast.Array elts ->
            let actual = List.length elts in
            if actual <> expected_size then
              [
                error ~sm_name:scope def.loc
                  (Fmt.str
                     "array default has %d element%s but declared size is %d"
                     actual
                     (if actual <> 1 then "s" else "")
                     expected_size);
              ]
            else []
        | _ -> []
      in
      match type_diags @ size_diags with
      | [] -> check_default ~scope tu_env (Array_def a) def
      | diags -> diags)

let check_array_def ~scope tu_env (a : Ast.def_array) =
  let diags = ref [] in
  let add ds = diags := List.rev_append ds !diags in
  let v, d = eval_expr ~scope tu_env a.size in
  add d;
  (match v with
  | Int n when n <= 0 ->
      add
        [
          error ~sm_name:scope a.size.loc
            (Fmt.str "array size must be positive (got %d)" n);
        ]
  | Int n when n > 0x7FFFFFFF ->
      add [ error ~sm_name:scope a.size.loc "array size too large" ]
  | _ -> ());
  add (check_type_string_size ~scope tu_env a.elt_type);
  add (check_format_against_type ~scope tu_env a.format a.elt_type);
  add (check_array_default ~scope tu_env a v);
  List.rev !diags

(* ── Enum definition checks ──────────────────────────────────────── *)

let check_enum_constant_types ~scope tu_env (e : Ast.def_enum) =
  List.concat_map
    (fun ann ->
      let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
      match c.value with
      | Some expr -> (
          let v, _ = eval_expr ~scope tu_env expr in
          match v with
          | String _ | Bool _ ->
              [
                error ~sm_name:scope expr.loc
                  (Fmt.str "enum constant '%s' value must be numeric"
                     c.name.data);
              ]
          | _ -> [])
      | None -> [])
    e.constants

let check_enum_duplicate_values ~scope tu_env (e : Ast.def_enum) =
  let values = Hashtbl.create 8 in
  let next_implicit = ref 0 in
  let diags = ref [] in
  List.iter
    (fun ann ->
      let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
      let value =
        match c.value with
        | Some expr -> (
            let v, _ = eval_expr ~scope tu_env expr in
            match v with
            | Int n ->
                next_implicit := n + 1;
                Some n
            | _ -> None)
        | None ->
            let n = !next_implicit in
            incr next_implicit;
            Some n
      in
      match value with
      | Some n -> (
          match Hashtbl.find_opt values n with
          | Some prev_name ->
              diags :=
                error ~sm_name:scope c.name.loc
                  (Fmt.str "enum constant '%s' has same value %d as '%s'"
                     c.name.data n prev_name)
                :: !diags
          | None -> Hashtbl.replace values n c.name.data)
      | None -> ())
    e.constants;
  (values, List.rev !diags)

let check_enum_mixed_values ~scope ~loc (e : Ast.def_enum) =
  let has_explicit = ref false in
  List.concat_map
    (fun ann ->
      let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
      match c.value with
      | Some _ ->
          has_explicit := true;
          []
      | None ->
          if !has_explicit then
            [
              error ~sm_name:scope loc
                (Fmt.str
                   "enum constant '%s' must have explicit value after explicit \
                    constant"
                   c.name.data);
            ]
          else [])
    e.constants

let enum_has_constant (e : Ast.def_enum) name =
  List.exists
    (fun ann ->
      let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
      c.name.data = name)
    e.constants

(* The type of the value [v], as fpp-check spells it. *)
let string_of_value_type = function
  | Int _ -> "Integer"
  | Float _ -> "F64"
  | Bool _ -> "bool"
  | String _ -> "string"
  | Enum { name; _ } -> "enum " ^ name
  | Array _ -> "an array"
  | Struct _ -> "a struct"
  | Unknown -> "an expression"

(* The default of [e] is an expression of the type [e]: one of its constants,
   in the scope of [e], or else a constant of [e] resolved in [tu_env]. *)
let check_enum_default ~scope tu_env (e : Ast.def_enum) =
  let rec strip (d : Ast.expr Ast.node) =
    match d.data with Ast.Paren inner -> strip inner | _ -> d
  in
  match e.default with
  | None -> []
  | Some d -> (
      let err fmt = Fmt.kstr (fun m -> [ error ~sm_name:scope d.loc m ]) fmt in
      match ((strip d).data, fst (eval_typed ~scope tu_env d)) with
      | Ast.Ident id, _ when enum_has_constant e id.data -> []
      | _, Enum { at; _ } when at = e.name.loc -> []
      | _, Enum { name; _ } ->
          err "cannot convert enum %s to enum %s in enum default" name
            e.name.data
      | _, _ -> (
          match Ast.qual_ident_of_expr (strip d) with
          | Some qi
            when Option.is_none (find tu_env (fun env -> env.constants) qi) ->
              err "enum default '%s' is not a valid enumerator"
                (Ast.string_of_qual_ident qi)
          | _ ->
              let v, _ = eval_typed ~scope tu_env d in
              err "cannot convert %s to enum %s in enum default"
                (string_of_value_type v) e.name.data))

let check_enum_def ~scope ~loc tu_env (e : Ast.def_enum) =
  let empty =
    if e.constants = [] then
      [
        error ~sm_name:scope loc
          (Fmt.str "enum '%s' has no constants" e.name.data);
      ]
    else []
  in
  let rep_type =
    match e.type_ with
    | Some t ->
        if not (is_integer_type t.data) then
          if not (is_integer_type_resolved tu_env t) then
            [
              error ~sm_name:scope t.loc
                (Fmt.str "enum rep type must be an integer type");
            ]
          else []
        else []
    | None -> []
  in
  let const_types = check_enum_constant_types ~scope tu_env e in
  let _, dup_diags = check_enum_duplicate_values ~scope tu_env e in
  let mixed = check_enum_mixed_values ~scope ~loc e in
  let default = check_enum_default ~scope tu_env e in
  empty @ rep_type @ const_types @ dup_diags @ mixed @ default

(* ── Struct definition checks ────────────────────────────────────── *)

let check_struct_mem_size ~scope tu_env (m : Ast.struct_type_member) =
  match m.size with
  | None -> []
  | Some sz -> (
      let v, d = eval_expr ~scope tu_env sz in
      d
      @
      match v with
      | Int n when n <= 0 ->
          [
            error ~sm_name:scope sz.loc
              (Fmt.str "struct member array size must be positive (got %d)" n);
          ]
      | String _ ->
          [
            error ~sm_name:scope sz.loc
              "struct member array size must be a numeric expression";
          ]
      | _ -> [])

let check_struct_member ~scope tu_env (m : Ast.struct_type_member) =
  check_type_string_size ~scope tu_env m.type_
  @ check_struct_mem_size ~scope tu_env m
  @ check_format_against_type ~scope tu_env m.format m.type_

let check_struct_def ~scope tu_env (s : Ast.def_struct) =
  let member_diags =
    List.concat_map
      (fun ann ->
        check_struct_member ~scope tu_env (Ast.unannotate ann).Ast.data)
      s.members
  in
  let default_diags =
    match s.default with
    | Some e -> (
        match e.data with
        | Ast.Struct ms ->
            let known =
              List.map
                (fun ann ->
                  let m : Ast.struct_type_member =
                    (Ast.unannotate ann).Ast.data
                  in
                  m.name.data)
                s.members
            in
            List.concat_map
              (fun (m : Ast.struct_member Ast.node) ->
                if not (List.mem m.data.name.data known) then
                  [
                    error ~sm_name:scope m.data.name.loc
                      (Fmt.str "unknown member '%s' in struct '%s' default"
                         m.data.name.data s.name.data);
                  ]
                else [])
              ms
        | _ -> [])
    | None -> []
  in
  let conversion_diags =
    match (s.default, default_diags) with
    | Some e, [] -> check_default ~scope tu_env (Struct_def s) e
    | _ -> []
  in
  member_diags @ default_diags @ conversion_diags

(* ── Type alias checks ───────────────────────────────────────────── *)

let check_type_def ~scope tu_env members =
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      match n.Ast.data with
      | Ast.Def_alias_type t -> (
          match t.type_.data with
          | Ast.String (Some sz) -> (
              let v, d = eval_expr ~scope tu_env sz in
              d
              @
              match v with
              | Int n when n < 0 ->
                  [
                    error ~sm_name:scope sz.loc
                      "string size must be non-negative";
                  ]
              | Int n when n > 0x7FFFFFFF ->
                  [ error ~sm_name:scope sz.loc "string size too large" ]
              | String _ ->
                  [
                    error ~sm_name:scope sz.loc
                      "string size must be a numeric expression";
                  ]
              | _ -> [])
          | _ -> [])
      | _ -> [])
    members

(* ── TU-level definition checks ──────────────────────────────────── *)

let check_definitions ~scope tu_env members =
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      match n.Ast.data with
      | Ast.Def_array a -> check_array_def ~scope tu_env a
      | Ast.Def_enum e -> check_enum_def ~scope ~loc:n.loc tu_env e
      | Ast.Def_struct s -> check_struct_def ~scope tu_env s
      | _ -> [])
    members

(* ── Dictionary displayability checks ─────────────────────────────── *)

let check_dictionary_defs ~scope tu_env members =
  let not_displayable (tn : Ast.type_name Ast.node) =
    not (displayable tu_env tn.data)
  in
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      match n.Ast.data with
      | Ast.Def_array a when a.dictionary && not_displayable a.elt_type ->
          [
            error ~sm_name:scope n.loc
              (Fmt.str "dictionary array '%s' element type is not displayable"
                 a.name.data);
          ]
      | Ast.Def_struct s when s.dictionary ->
          List.filter_map
            (fun ann ->
              let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
              if not_displayable m.type_ then
                Some
                  (error ~sm_name:scope n.loc
                     (Fmt.str
                        "dictionary struct '%s' member '%s' type is not \
                         displayable"
                        s.name.data m.name.data))
              else None)
            s.members
      | Ast.Def_alias_type t when t.dictionary && not_displayable t.type_ ->
          [
            error ~sm_name:scope n.loc
              (Fmt.str "dictionary type '%s' aliases a non-displayable type"
                 t.name.data);
          ]
      | Ast.Def_constant c when c.dictionary -> (
          match fst (eval_expr ~scope tu_env c.value) with
          | Array _ | Struct _ ->
              [
                error ~sm_name:scope n.loc
                  (Fmt.str
                     "dictionary constant '%s' must have a numeric, Boolean, \
                      string or enum type"
                     c.name.data);
              ]
          | _ -> [])
      | _ -> [])
    members

(* ── Entry point ───────────────────────────────────────────────────── *)

let run ~scope tu_env members =
  let exprs = in_scopes check_constant_exprs ~scope tu_env members in
  let undef = check_undef_constants ~scope ~root_env:tu_env tu_env members in
  let spec_locs = check_spec_locs ~scope tu_env members in
  let defs = in_scopes check_definitions ~scope tu_env members in
  let type_defs = check_type_def ~scope tu_env members in
  let dictionary = in_scopes check_dictionary_defs ~scope tu_env members in
  exprs @ undef @ spec_locs @ defs @ type_defs @ dictionary
