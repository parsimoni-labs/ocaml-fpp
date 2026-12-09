open Check_env
open Check_tu_env

type type_rule = Enum | Integer_alias | Signed_alias | Unsigned_alias
type constant_rule = Integer | Nonnegative | Positive | String_size

let type_rules =
  [
    ("Fw.DpCfg.ProcType", Enum);
    ("Fw.DpState", Enum);
    ("FwAssertArgType", Integer_alias);
    ("FwChanIdType", Integer_alias);
    ("FwDpIdType", Integer_alias);
    ("FwDpPriorityType", Integer_alias);
    ("FwEnumStoreType", Integer_alias);
    ("FwEventIdType", Integer_alias);
    ("FwIndexType", Signed_alias);
    ("FwOpcodeType", Integer_alias);
    ("FwPacketDescriptorType", Integer_alias);
    ("FwPrmIdType", Integer_alias);
    ("FwQueuePriorityType", Integer_alias);
    ("FwSignedSizeType", Signed_alias);
    ("FwSizeStoreType", Integer_alias);
    ("FwSizeType", Unsigned_alias);
    ("FwTaskPriorityType", Integer_alias);
    ("FwTimeBaseStoreType", Integer_alias);
    ("FwTimeContextStoreType", Integer_alias);
    ("FwTlmPacketizeIdType", Integer_alias);
    ("FwTraceIdType", Integer_alias);
  ]

let constant_rules =
  [
    ("FW_ASSERT_COUNT_MAX", Nonnegative);
    ("FW_CMD_ARG_BUFFER_MAX_SIZE", Positive);
    ("FW_CMD_STRING_MAX_SIZE", String_size);
    ("FW_COM_BUFFER_MAX_SIZE", Positive);
    ("FW_CONTEXT_DONT_CARE", Integer);
    ("FW_FILE_BUFFER_MAX_SIZE", Positive);
    ("FW_FIXED_LENGTH_STRING_SIZE", String_size);
    ("FW_INTERNAL_INTERFACE_STRING_MAX_SIZE", String_size);
    ("FW_LOG_BUFFER_MAX_SIZE", Positive);
    ("FW_LOG_STRING_MAX_SIZE", String_size);
    ("FW_LOG_TEXT_BUFFER_SIZE", Positive);
    ("FW_OBJ_SIMPLE_REG_BUFF_SIZE", Positive);
    ("FW_OBJ_SIMPLE_REG_ENTRIES", Positive);
    ("FW_PARAM_BUFFER_MAX_SIZE", Positive);
    ("FW_PARAM_STRING_MAX_SIZE", String_size);
    ("FW_QUEUE_NAME_BUFFER_SIZE", Positive);
    ("FW_QUEUE_SIMPLE_QUEUE_ENTRIES", Positive);
    ("FW_SERIALIZE_FALSE_VALUE", Integer);
    ("FW_SERIALIZE_TRUE_VALUE", Integer);
    ("FW_SM_SIGNAL_BUFFER_MAX_SIZE", Positive);
    ("FW_STATEMENT_ARG_BUFFER_MAX_SIZE", Positive);
    ("FW_TASK_NAME_BUFFER_SIZE", Positive);
    ("FW_TLM_BUFFER_MAX_SIZE", Positive);
    ("FW_TLM_STRING_MAX_SIZE", String_size);
    ("Fw.DpCfg.CONTAINER_USER_DATA_SIZE", Positive);
  ]

(* The primitive integer type that [tn] stands for in [env] once aliases are
   followed, [`Other] if it stands for another type, [`Unknown] if it names
   nothing or an alias in a cycle. *)
let underlying env (tn : Ast.type_name) =
  match underlying_type ~visited:[] env tn with
  | Primitive (Ast.Int k) -> `Int k
  | Primitive _ | Defined _ -> `Other
  | Unknown_type -> `Unknown

let signed k = fst (int_type k) = `Signed

let check_type ~scope ~loc env name def rule =
  let fail what =
    [ errorf ~scope loc "framework type '%s' must be %s" name what ]
  in
  let alias what ok =
    match def with
    | Alias_def t -> (
        match underlying env t.data with
        | `Int k when ok k -> []
        | `Unknown -> []
        | `Int _ | `Other -> fail what)
    | _ -> fail what
  in
  match rule with
  | Enum -> ( match def with Enum_def _ -> [] | _ -> fail "an enum")
  | Integer_alias -> alias "an alias of an integer type" (fun _ -> true)
  | Signed_alias -> alias "an alias of a signed integer type" signed
  | Unsigned_alias ->
      alias "an alias of an unsigned integer type" (fun k -> not (signed k))

let constant_rule = function
  | Integer -> "an integer constant"
  | Nonnegative -> "a nonnegative integer constant"
  | Positive -> "a positive integer constant"
  | String_size -> "a string size constant"

(* As fpp-check, an integer that a framework definition does not allow is an
   invalid integer value, and an invalid string size is annotated with the
   rule of the definition. *)
let check_constant ~scope ~loc env name (c : Ast.def_constant) rule =
  let reason = Fmt.str "framework definition '%s' must be %s" name in
  let integer n =
    invalid_integer ~scope c.value.loc (Int.to_string n)
      (reason (constant_rule rule))
  in
  let annotate =
    List.map (fun (d : diagnostic) ->
        { d with msg = Fmt.str "%s: %s" d.msg (reason (constant_rule rule)) })
  in
  match (fst (eval_typed ~scope env c.value), rule) with
  | Int n, Nonnegative when n < 0 -> integer n
  | Int n, Positive when n <= 0 -> integer n
  | Int n, String_size -> annotate (check_string_size ~scope c.value n)
  | (Int _ | Unknown), _ -> []
  | (Float _ | String _ | Bool _ | Enum _ | Array _ | Struct _), _ ->
      [
        errorf ~scope loc "framework constant '%s' must have an integer type"
          name;
      ]

(* The error that the framework definition [name] at [loc] is inside a scope
   of [scope] that is not a module: the innermost one. *)
let check_qualifiers ~scope ~loc name =
  let outer, _ =
    List.fold_left
      (fun (outer, prefix) (kind, id) ->
        let prefix = prefix @ [ id ] in
        ((if kind = `Module then outer else Some (kind, prefix)), prefix))
      (None, []) scope
  in
  match outer with
  | None -> []
  | Some (kind, prefix) ->
      [
        errorf ~scope loc
          "framework definition '%s' must have module qualifiers, but '%s' is \
           a %s"
          name (String.concat "." prefix)
          (string_of_symbol_kind
             (match kind with
             | `Module -> Module
             | `Component -> Component
             | `State_machine -> State_machine
             | `Topology -> Topology));
      ]

let check_member ~scope env (n : Ast.module_member Ast.node) =
  let loc = n.loc in
  match (n.data, type_def n.data) with
  | _, Some (id, def) -> (
      let name = qualified scope id.data in
      match List.assoc_opt name type_rules with
      | Some rule ->
          check_type ~scope ~loc env name def rule
          @ check_qualifiers ~scope ~loc name
      | None -> [])
  | Ast.Def_constant c, None -> (
      let name = qualified scope c.name.data in
      match List.assoc_opt name constant_rules with
      | Some rule ->
          check_constant ~scope ~loc env name c rule
          @ check_qualifiers ~scope ~loc name
      | None -> [])
  | _ -> []

let run ~scope env members = in_scopes check_member ~scope env members
