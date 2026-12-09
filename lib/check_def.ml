open Check_env
open Check_tu_env

let check_constant_exprs ~scope tu_env (n : Ast.module_member Ast.node) =
  let default e =
    check_expr ~scope tu_env e @ check_struct_expr_dupes ~scope e
  in
  match n.data with
  | Ast.Def_constant c ->
      check_array_expr ~scope tu_env c.value
      @ check_struct_expr_dupes ~scope c.value
  | Ast.Def_array a -> opt default a.default
  | Ast.Def_enum e ->
      each
        (fun (c : Ast.def_enum_constant) ->
          opt (fun x -> check_expr ~scope tu_env (in_enum e x)) c.value)
        e.constants
      @ opt (check_expr ~scope tu_env) e.default
  | Ast.Def_struct s -> opt default s.default
  | _ -> []

(* Whether each type and constant definition of a module, by the location of
   its name, is a dictionary definition: fpp-check matches the location
   specifiers of these definitions only. *)
let module_dictionary_flags members =
  let flags = Hashtbl.create 16 in
  let rec add members =
    List.iter
      (fun (_, ann) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_abs_type t -> Hashtbl.replace flags t.name.loc false
        | Ast.Def_alias_type t -> Hashtbl.replace flags t.name.loc t.dictionary
        | Ast.Def_array a -> Hashtbl.replace flags a.name.loc a.dictionary
        | Ast.Def_struct s -> Hashtbl.replace flags s.name.loc s.dictionary
        | Ast.Def_enum e -> Hashtbl.replace flags e.name.loc e.dictionary
        | Ast.Def_constant c -> Hashtbl.replace flags c.name.loc c.dictionary
        | Ast.Def_module_template t -> add t.members
        | _ -> ())
      (Ast.in_modules members)
  in
  add members;
  flags

(* The file that the path of [sl] names: relative to the file of [sl]. *)
let specified (sl : Ast.spec_loc) =
  Path.normalize (Path.resolve ~from:sl.path.loc.file sl.path.data)

(* The path of [sl] names the file that holds [def], or the expansion that
   [def] is in. *)
let check_path ~scope (def : Ast.loc) (sl : Ast.spec_loc) =
  let actual = Ast.tu_loc def in
  if specified sl <> Path.normalize actual.file then
    [
      error ~scope sl.path.loc
        (Fmt.str
           "location path '%s' does not name the file of the definition at %a"
           sl.path.data Ast.pp_loc actual);
    ]
  else []

(* The qualified name of [qi], named in the module [path]. *)
let in_module path (qi : Ast.qual_ident Ast.node) =
  let name = List.map (fun (id : Ast.ident Ast.node) -> id.data) in
  if Ast.is_absolute qi.data then name (Ast.list_of_qual_ident qi.data)
  else path @ name (Ast.list_of_qual_ident qi.data)

(* The kinds of the definitions that a location specifier of [kind] names. *)
let located_kinds : Ast.loc_spec_kind -> symbol_kind list = function
  | Type | Dictionary_type -> [ Type ]
  | Constant | Dictionary_constant -> [ Constant ]
  | Component -> [ Component ]
  | Component_instance | Topology -> [ Instance; Topology ]
  | Interface -> [ Interface ]
  | Port -> [ Port ]
  | State_machine -> [ State_machine ]
  | System -> [ System ]
  | Template -> [ Template ]

let is_dictionary : Ast.loc_spec_kind -> bool = function
  | Dictionary_type | Dictionary_constant -> true
  | _ -> false

(* The kind of the definitions that a specifier of [kind] locates. *)
let located : Ast.loc_spec_kind -> Ast.loc_spec_kind = function
  | Dictionary_type -> Type
  | Dictionary_constant -> Constant
  | kind -> kind

(* The key of the location specifier [sl] in the module [scope]: as in the
   spec, it names a definition of that module, of its kind, and its name is
   not resolved in the enclosing modules. *)
let spec_loc_key ~scope (sl : Ast.spec_loc) =
  (located sl.kind, in_module (List.map snd scope) sl.name)

let misuse ~scope ~loc (sl : Ast.spec_loc) fmt =
  [ error ~scope loc (Fmt.str fmt (Ast.string_of_qual_ident sl.name.data)) ]

(* A location specifier [sl] at [loc] that repeats [first] agrees with it on
   the path and on whether it is a dictionary definition. *)
let check_repeated_spec_loc ~scope ~loc (sl : Ast.spec_loc)
    (first : Ast.spec_loc) =
  if specified first <> specified sl then
    [
      error ~scope sl.path.loc
        (Fmt.str "inconsistent location path '%s' (also located at '%s')"
           sl.path.data first.path.data);
    ]
  else if is_dictionary first.kind <> is_dictionary sl.kind then
    misuse ~scope ~loc sl
      "inconsistent location specifiers of '%s': one specifies dictionary and \
       one does not"
  else []

(* The first location specifier [sl] of a name at [loc] names its definition,
   if this translation unit holds it, in the file it names, and says whether
   it is a dictionary definition as [flags] says. *)
let check_first_spec_loc ~scope ~flags ~loc tu_env (sl : Ast.spec_loc) =
  let _, qualified = spec_loc_key ~scope sl in
  let misuse fmt = misuse ~scope ~loc sl fmt in
  let want = located_kinds sl.kind in
  let def =
    match
      List.find_map (fun k -> named (use_group k) tu_env qualified) want
    with
    | Some (_, s) when List.mem (kind s) want -> Some s.loc
    | _ -> None
  in
  match def with
  | None -> []
  | Some def -> (
      match (check_path ~scope def sl, Hashtbl.find_opt flags def, sl.kind) with
      | (_ :: _ as errs), _, _ -> errs
      | [], Some false, Ast.Dictionary_type ->
          misuse
            "locate dictionary type '%s' does not match a dictionary definition"
      | [], Some false, Ast.Dictionary_constant ->
          misuse
            "locate dictionary constant '%s' does not match a dictionary \
             definition"
      | [], Some true, Ast.Type ->
          misuse "type '%s' is a dictionary type; use 'locate dictionary type'"
      | [], Some true, Ast.Constant ->
          misuse
            "constant '%s' is a dictionary constant; use 'locate dictionary \
             constant'"
      | [], _, _ -> [])

(* The specifiers of a name agree with the first one, where its definition is
   checked. Location specifiers in a template body resolve where the template
   is defined. *)
let check_spec_locs ~scope tu_env root =
  let flags = module_dictionary_flags root in
  let rec go ~scope tu_env (n : Ast.module_member Ast.node) =
    match n.data with
    | Ast.Spec_loc sl -> [ (scope, n.loc, tu_env, sl) ]
    | Ast.Def_module_template t -> in_scopes go ~scope tu_env t.members
    | _ -> []
  in
  let specs = in_scopes go ~scope tu_env root in
  let repeated =
    repeats (fun (scope, _, _, sl) -> [ spec_loc_key ~scope sl ]) specs
  in
  List.concat_map
    (fun ((scope, loc, tu_env, sl) as spec) ->
      match List.find_opt (fun (s, _, _) -> s == spec) repeated with
      | Some (_, _, (_, _, _, first)) ->
          check_repeated_spec_loc ~scope ~loc sl first
      | None -> check_first_spec_loc ~scope ~flags ~loc tu_env sl)
    specs

let check_type_string_size ~scope tu_env (type_node : Ast.type_name Ast.node) =
  match type_node.data with
  | Ast.String (Some sz) -> (
      let v, d = eval_expr ~scope tu_env sz in
      d
      @
      match int_of_value v with
      | Some n when n < 0 ->
          [ error ~scope sz.loc "string size must be non-negative" ]
      | Some n when n > max_int32 ->
          [ error ~scope sz.loc "string size too large" ]
      | _ -> check_numeric ~scope sz.loc "string size" v)
  | _ -> []

let check_format_against_type ~scope tu_env fmt_opt type_node =
  match fmt_opt with
  | None -> []
  | Some fmt -> check_format ~scope tu_env fmt [ type_node ]

(* The default [e] of the type [name] converts to it. *)
let check_own_default ~scope tu_env (name : Ast.ident Ast.node) e =
  check_converts ~scope tu_env e
    (Ast.Qual { name with data = Unqualified name })

let check_array_def ~scope tu_env (a : Ast.def_array) =
  let diags = ref [] in
  let add ds = diags := List.rev_append ds !diags in
  let v, d = eval_expr ~scope tu_env a.size in
  add d;
  (match int_of_value v with
  | Some n when n <= 0 ->
      add
        [
          error ~scope a.size.loc
            (Fmt.str "array size must be positive (got %d)" n);
        ]
  | Some n when n > max_int32 ->
      add [ error ~scope a.size.loc "array size too large" ]
  | _ -> add (check_numeric ~scope a.size.loc "array size" v));
  add (check_type_string_size ~scope tu_env a.elt_type);
  add (check_format_against_type ~scope tu_env a.format a.elt_type);
  add (opt (check_own_default ~scope tu_env a.name) a.default);
  List.rev !diags

let check_enum_constant_types ~scope tu_env (e : Ast.def_enum) =
  List.concat_map
    (fun ann ->
      let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
      match c.value with
      | Some expr ->
          let v, _ = eval_expr ~scope tu_env (in_enum e expr) in
          check_numeric ~scope expr.loc
            (Fmt.str "enum constant '%s' value" c.name.data)
            v
      | None -> [])
    e.constants

let check_enum_duplicate_values ~scope tu_env (e : Ast.def_enum) =
  List.map
    (fun ( ((c : Ast.def_enum_constant), n),
           _,
           ((first : Ast.def_enum_constant), _) ) ->
      duplicate ~scope ~previous:"occurrence" c.name.loc
        (Fmt.str "enum constant '%s' has same value %d as '%s'" c.name.data n
           first.name.data)
        first.name.loc)
    (repeats
       (fun (_, n) -> [ n ])
       (List.of_seq
          (Seq.filter_map
             (fun (c, value) -> Option.map (fun n -> (c, n)) value)
             (enum_values ~scope tu_env e))))

let check_enum_mixed_values ~scope ~loc (e : Ast.def_enum) =
  let explicit ann =
    let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
    Option.is_some c.value
  in
  if List.exists explicit e.constants && not (List.for_all explicit e.constants)
  then [ error ~scope loc "enum constants must be all explicit or all implied" ]
  else []

(* The default of [e] is one of its constants, named in the scope of [e], or
   else a value that converts to [e]. *)
(* The default of [e], once its names are defined. *)
let check_enum_default ~scope tu_env (e : Ast.def_enum) =
  match e.default with
  | None -> []
  | Some d -> (
      let d = in_enum e d in
      match check_names ~scope tu_env d with
      | [] -> check_own_default ~scope tu_env e.name d
      | _ -> [])

let check_enum_def ~scope ~loc tu_env (e : Ast.def_enum) =
  let empty =
    if e.constants = [] then
      [ error ~scope loc (Fmt.str "enum '%s' has no constants" e.name.data) ]
    else []
  in
  let rep_type =
    match e.type_ with
    | Some t ->
        if not (is_integer_type_resolved tu_env t) then
          [ error ~scope t.loc "enum rep type must be an integer type" ]
        else []
    | None -> []
  in
  let const_types = check_enum_constant_types ~scope tu_env e in
  let dup_diags = check_enum_duplicate_values ~scope tu_env e in
  let mixed = check_enum_mixed_values ~scope ~loc e in
  let default = check_enum_default ~scope tu_env e in
  empty @ rep_type @ const_types @ dup_diags @ mixed @ default

let check_struct_mem_size ~scope tu_env (m : Ast.struct_type_member) =
  match m.size with
  | None -> []
  | Some sz -> (
      let v, d = eval_expr ~scope tu_env sz in
      d
      @
      match int_of_value v with
      | Some n when n <= 0 ->
          [
            error ~scope sz.loc
              (Fmt.str "struct member array size must be positive (got %d)" n);
          ]
      | _ -> check_numeric ~scope sz.loc "struct member array size" v)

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
  member_diags @ opt (check_own_default ~scope tu_env s.name) s.default

let check_definitions ~scope tu_env (n : Ast.module_member Ast.node) =
  match n.data with
  | Ast.Def_alias_type t -> check_type_string_size ~scope tu_env t.type_
  | Ast.Def_array a -> check_array_def ~scope tu_env a
  | Ast.Def_enum e -> check_enum_def ~scope ~loc:n.loc tu_env e
  | Ast.Def_struct s -> check_struct_def ~scope tu_env s
  | _ -> []

let check_dictionary_defs ~scope tu_env (n : Ast.module_member Ast.node) =
  let not_displayable (tn : Ast.type_name Ast.node) =
    not (displayable tu_env tn.data)
  in
  match n.data with
  | Ast.Def_array a when a.dictionary && not_displayable a.elt_type ->
      [
        error ~scope n.loc
          (Fmt.str "dictionary array '%s' element type is not displayable"
             a.name.data);
      ]
  | Ast.Def_struct s when s.dictionary ->
      List.filter_map
        (fun ann ->
          let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
          if not_displayable m.type_ then
            Some
              (error ~scope n.loc
                 (Fmt.str
                    "dictionary struct '%s' member '%s' type is not displayable"
                    s.name.data m.name.data))
          else None)
        s.members
  | Ast.Def_alias_type t when t.dictionary && not_displayable t.type_ ->
      [
        error ~scope n.loc
          (Fmt.str "dictionary type '%s' aliases a non-displayable type"
             t.name.data);
      ]
  | Ast.Def_constant c when c.dictionary -> (
      match fst (eval_expr ~scope tu_env c.value) with
      | Array _ | Struct _ ->
          [
            error ~scope n.loc
              (Fmt.str
                 "dictionary constant '%s' must have a numeric, Boolean, \
                  string or enum type"
                 c.name.data);
          ]
      | _ -> [])
  | _ -> []

let run ~scope tu_env members =
  let exprs = in_scopes check_constant_exprs ~scope tu_env members in
  let spec_locs = check_spec_locs ~scope tu_env members in
  let defs = in_scopes check_definitions ~scope tu_env members in
  let dictionary = in_scopes check_dictionary_defs ~scope tu_env members in
  exprs @ spec_locs @ defs @ dictionary
