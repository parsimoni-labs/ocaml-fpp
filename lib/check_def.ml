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
      | Ast.Def_array a ->
          let size_diags = check_expr ~scope tu_env a.size in
          let default_diags =
            match a.default with
            | Some e ->
                check_expr ~scope tu_env e @ check_struct_expr_dupes ~scope e
            | None -> []
          in
          size_diags @ default_diags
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

(* Whether [qi], or a prefix of it that is not a module, names a symbol. *)
let any_prefix_resolves tu_env qi =
  let rec prefix = function
    | Ast.Unqualified _ | Ast.Absolute _ -> false
    | Ast.Qualified (q, _) -> (
        match resolve_symbol tu_env q.data with
        | Some (Module, _) | None -> prefix q.data
        | Some _ -> true)
  in
  Option.is_some (resolve_symbol tu_env qi) || prefix qi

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
        | Some qi ->
            if any_prefix_resolves tu_env qi || any_prefix_resolves root_env qi
            then []
            else
              let dot = if Ast.is_absolute qi then "." else "" in
              [
                error ~sm_name:scope e.loc
                  (Fmt.str "undefined symbol '%s%s'" dot
                     (Ast.string_of_qual_ident qi));
              ]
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

let def_is_dictionary name members =
  List.exists
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_alias_type t -> t.name.data = name && t.dictionary
      | Ast.Def_array a -> a.name.data = name && a.dictionary
      | Ast.Def_struct s -> s.name.data = name && s.dictionary
      | Ast.Def_enum e -> e.name.data = name && e.dictionary
      | Ast.Def_constant c -> c.name.data = name && c.dictionary
      | _ -> false)
    members

(* The definitions of a scope that a dictionary specifier may mark or that a
   dictionary definition may name, with the scopes nested in it. *)
type def =
  | Abs of Ast.ident Ast.node
  | Alias of Ast.def_alias_type
  | Array of Ast.def_array
  | Struct of Ast.def_struct
  | Constant of Ast.def_constant
  | Scope of string * def list

let state_machine_defs (sm : Ast.def_state_machine) =
  let defs =
    List.filter_map
      (fun (ann : Ast.state_machine_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_abs_type t -> Some (Abs t.name)
        | Ast.Def_alias_type t -> Some (Alias t)
        | Ast.Def_array a -> Some (Array a)
        | Ast.Def_struct s -> Some (Struct s)
        | Ast.Def_constant c -> Some (Constant c)
        | _ -> None)
      (Option.value ~default:[] sm.members)
  in
  Scope (sm.name.data, defs)

let component_defs members =
  List.filter_map
    (fun (ann : Ast.component_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_abs_type t -> Some (Abs t.name)
      | Ast.Def_alias_type t -> Some (Alias t)
      | Ast.Def_array a -> Some (Array a)
      | Ast.Def_struct s -> Some (Struct s)
      | Ast.Def_constant c -> Some (Constant c)
      | Ast.Def_state_machine sm -> Some (state_machine_defs sm)
      | _ -> None)
    members

let rec module_defs members =
  List.filter_map
    (fun (ann : Ast.module_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_abs_type t -> Some (Abs t.name)
      | Ast.Def_alias_type t -> Some (Alias t)
      | Ast.Def_array a -> Some (Array a)
      | Ast.Def_struct s -> Some (Struct s)
      | Ast.Def_constant c -> Some (Constant c)
      | Ast.Def_module m -> Some (Scope (m.name.data, module_defs m.members))
      | Ast.Def_component c ->
          Some (Scope (c.name.data, component_defs c.members))
      | Ast.Def_state_machine sm -> Some (state_machine_defs sm)
      | _ -> None)
    members

let rec displayable defs (tn : Ast.type_name) =
  match tn with
  | Ast.Bool | Ast.Int _ | Ast.Float _ | Ast.String _ -> true
  | Ast.Qual qi -> (
      let name = Ast.string_of_qual_ident qi.data in
      let named = function
        | Abs n when n.Ast.data = name -> Some `Abstract
        | Alias t when t.name.data = name -> Some (`Types [ t.type_.data ])
        | Array a when a.name.data = name -> Some (`Types [ a.elt_type.data ])
        | Struct s when s.name.data = name ->
            Some
              (`Types
                 (List.map
                    (fun ann ->
                      let m : Ast.struct_type_member =
                        (Ast.unannotate ann).Ast.data
                      in
                      m.type_.data)
                    s.members))
        | _ -> None
      in
      match List.find_map named (List.rev defs) with
      | None -> true
      | Some `Abstract -> false
      | Some (`Types tns) -> List.for_all (displayable defs) tns)

let is_type_displayable members tn = displayable (module_defs members) tn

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

(* The path of [sl] names the file that holds the definition [def], if this
   translation unit holds it, and the same path as the other specifiers of
   [def], which [seen] records. *)
let check_path ~scope ~seen def (sl : Ast.spec_loc) =
  let path = sl.path.data in
  let source_base = Filename.basename sl.path.loc.file in
  let declared_base = Filename.basename path in
  match def with
  | None -> []
  | Some (def : Ast.loc) -> (
      let key = (sl.kind, def.file, def.line, def.col) in
      match Hashtbl.find_opt seen key with
      | Some first when first <> path ->
          [
            error ~sm_name:scope sl.path.loc
              (Fmt.str "inconsistent location path '%s' (also located at '%s')"
                 path first);
          ]
      | _ ->
          Hashtbl.replace seen key path;
          if source_base <> declared_base && declared_base <> "" then
            [
              error ~sm_name:scope sl.path.loc
                (Fmt.str "location path '%s' does not match source file '%s'"
                   path source_base);
            ]
          else [])

let check_spec_loc ~scope ~seen ~root tu_env members (sl : Ast.spec_loc) =
  let name = Ast.string_of_qual_ident sl.name.data in
  let from = if Ast.is_absolute sl.name.data then root else members in
  let def =
    match sl.kind with
    | Ast.Template ->
        def_loc
          (function Ast.Def_module_template t -> Some t.name | _ -> None)
          from sl.name.data
    | Ast.System ->
        def_loc
          (function Ast.Def_system s -> Some s.name | _ -> None)
          from sl.name.data
    | _ -> Option.map snd (resolve_symbol tu_env sl.name.data)
  in
  let path () = check_path ~scope ~seen def sl in
  let dictionary = def_is_dictionary name members in
  let misuse fmt = [ error ~sm_name:scope sl.name.loc (Fmt.str fmt name) ] in
  match sl.kind with
  | (Ast.Dictionary_type | Ast.Dictionary_constant) when not dictionary ->
      misuse
        (if sl.kind = Ast.Dictionary_type then
           "locate dictionary type '%s' does not match a dictionary definition"
         else
           "locate dictionary constant '%s' does not match a dictionary \
            definition")
  | Ast.Type when dictionary ->
      misuse "type '%s' is a dictionary type; use 'locate dictionary type'"
  | Ast.Constant when dictionary ->
      misuse
        "constant '%s' is a dictionary constant; use 'locate dictionary \
         constant'"
  | _ -> path ()

(* Location specifiers in a template body resolve where the template is
   defined. *)
let check_spec_locs ~scope tu_env root =
  let seen = Hashtbl.create 16 in
  let rec go ~scope tu_env members =
    List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Spec_loc sl -> check_spec_loc ~scope ~seen ~root tu_env members sl
        | Ast.Def_module m ->
            go
              ~scope:(scope ^ "." ^ m.name.data)
              (enter_module tu_env m.name.data)
              m.members
        | Ast.Def_module_template t -> go ~scope tu_env t.members
        | _ -> [])
      members
  in
  go ~scope tu_env root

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

let check_format_against_type ~scope tu_env fmt_opt type_node desc =
  match fmt_opt with
  | None -> []
  | Some (fmt : string Ast.node) -> (
      check_format_string ~scope fmt.loc fmt.data 1
      @
      let spec = extract_format_spec fmt.data in
      match spec with
      | Integer ->
          if
            (not (is_integer_type type_node.Ast.data))
            && not (is_integer_type_resolved tu_env type_node)
          then
            [
              error ~sm_name:scope fmt.loc
                (Fmt.str "format specifier requires integer type for %s" desc);
            ]
          else []
      | Float prec -> (
          (if
             (not (is_float_type type_node.Ast.data))
             && not (is_float_type_resolved tu_env type_node)
           then
             [
               error ~sm_name:scope fmt.loc
                 (Fmt.str "format specifier requires floating-point type for %s"
                    desc);
             ]
           else [])
          @
          match prec with
          | Some n when n > 100 ->
              [
                error ~sm_name:scope fmt.loc
                  (Fmt.str "precision value %d is out of range" n);
              ]
          | _ -> [])
      | Default ->
          if
            (not (is_numeric_type type_node.Ast.data))
            && not (is_numeric_resolved_tu tu_env type_node)
          then
            [
              error ~sm_name:scope fmt.loc
                (Fmt.str "format specifier on non-numeric %s" desc);
            ]
          else [])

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
  add
    (check_format_against_type ~scope tu_env a.format a.elt_type
       (Fmt.str "array '%s'" a.name.data));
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

let check_enum_mixed_values ~scope (e : Ast.def_enum) =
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
              error ~sm_name:scope c.name.loc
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

(* The enum of the constant that [e] denotes in [env], through the constants
   that it names, if it denotes one. *)
let enum_of_expr env e =
  let rec go visited env (e : Ast.expr Ast.node) =
    match (e.data, Ast.qual_ident_of_expr e) with
    | Ast.Paren inner, _ -> go visited env inner
    | _, None -> None
    | _, Some qi -> (
        match find env (fun env -> env.constants) qi with
        | Some (env, c) when not (List.mem c.name.loc visited) ->
            go (c.name.loc :: visited) env c.value
        | Some _ -> None
        | None -> (
            match qi with
            | Ast.Qualified (q, id) -> (
                match find env (fun env -> env.enums) q.data with
                | Some (_, en) when enum_has_constant en id.data -> Some en
                | _ -> None)
            | Ast.Unqualified _ | Ast.Absolute _ -> None))
  in
  go [] env e

(* The type of the value [v], as fpp-check spells it. *)
let string_of_value_type = function
  | Int _ -> "Integer"
  | Float _ -> "F64"
  | Bool _ -> "bool"
  | String _ -> "string"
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
      match ((strip d).data, enum_of_expr tu_env d) with
      | Ast.Ident id, _ when enum_has_constant e id.data -> []
      | _, Some en when en.name.loc = e.name.loc -> []
      | _, Some en ->
          err "cannot convert enum %s to enum %s in enum default" en.name.data
            e.name.data
      | _, None -> (
          match Ast.qual_ident_of_expr (strip d) with
          | Some qi
            when Option.is_none (find tu_env (fun env -> env.constants) qi) ->
              err "enum default '%s' is not a valid enumerator"
                (Ast.string_of_qual_ident qi)
          | _ ->
              let v, _ = eval_expr ~scope tu_env d in
              err "cannot convert %s to enum %s in enum default"
                (string_of_value_type v) e.name.data))

let check_enum_def ~scope tu_env (e : Ast.def_enum) =
  let empty =
    if e.constants = [] then
      [
        error ~sm_name:scope e.name.loc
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
  let mixed = check_enum_mixed_values ~scope e in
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
      (Fmt.str "member '%s'" m.name.data)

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

(* ── Array enum default check ─────────────────────────────────────── *)

let is_enum_type members (tn : Ast.type_name) =
  match tn with
  | Ast.Qual qi ->
      let name = Ast.string_of_qual_ident qi.data in
      List.exists
        (fun ann ->
          match (Ast.unannotate ann).Ast.data with
          | Ast.Def_enum e -> e.name.data = name
          | _ -> false)
        members
  | _ -> false

let check_enum_array_default ~scope members (a : Ast.def_array) =
  if not (is_enum_type members a.elt_type.data) then []
  else
    match a.default with
    | None -> []
    | Some def -> (
        match def.data with
        | Ast.Literal (Ast.Int _)
        | Ast.Literal (Ast.Float _)
        | Ast.Literal (Ast.Bool _) ->
            [
              error ~sm_name:scope def.loc
                (Fmt.str
                   "array '%s' default must use an enum constant, not a literal"
                   a.name.data);
            ]
        | _ -> [])

(* ── TU-level definition checks ──────────────────────────────────── *)

let check_definitions ~scope tu_env members =
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      match n.Ast.data with
      | Ast.Def_array a ->
          check_array_def ~scope tu_env a
          @ check_enum_array_default ~scope members a
      | Ast.Def_enum e -> check_enum_def ~scope tu_env e
      | Ast.Def_struct s -> check_struct_def ~scope tu_env s
      | _ -> [])
    members

(* ── Dictionary displayability checks ─────────────────────────────── *)

let rec check_displayable_defs ~scope defs =
  List.concat_map
    (function
      | Array a when a.dictionary && not (displayable defs a.elt_type.data) ->
          [
            error ~sm_name:scope a.name.loc
              (Fmt.str "dictionary array '%s' element type is not displayable"
                 a.name.data);
          ]
      | Struct s when s.dictionary ->
          List.concat_map
            (fun ann ->
              let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
              if not (displayable defs m.type_.data) then
                [
                  error ~sm_name:scope m.name.loc
                    (Fmt.str
                       "dictionary struct '%s' member '%s' type is not \
                        displayable"
                       s.name.data m.name.data);
                ]
              else [])
            s.members
      | Alias t when t.dictionary && not (displayable defs t.type_.data) ->
          [
            error ~sm_name:scope t.name.loc
              (Fmt.str "dictionary type '%s' aliases a non-displayable type"
                 t.name.data);
          ]
      | Constant { dictionary = true; name; value = { data = Ast.Struct _; _ } }
        ->
          [
            error ~sm_name:scope name.loc
              (Fmt.str "dictionary constant '%s' has a non-displayable value"
                 name.data);
          ]
      | Scope (name, defs) ->
          check_displayable_defs ~scope:(scope ^ "." ^ name) defs
      | _ -> [])
    defs

(* ── Entry point ───────────────────────────────────────────────────── *)

let run ~scope tu_env members =
  let exprs = in_scopes check_constant_exprs ~scope tu_env members in
  let undef = check_undef_constants ~scope ~root_env:tu_env tu_env members in
  let spec_locs = check_spec_locs ~scope tu_env members in
  let defs = in_scopes check_definitions ~scope tu_env members in
  let type_defs = check_type_def ~scope tu_env members in
  let displayable = check_displayable_defs ~scope (module_defs members) in
  exprs @ undef @ spec_locs @ defs @ type_defs @ displayable
