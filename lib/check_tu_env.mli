(** Environments of translation-unit checks.

    [Check_tu_env] holds the symbol environment of a translation unit, symbol
    resolution and constant evaluation, which the translation-unit check modules
    share. This module is internal to the [fpp] library.

    {1:kinds Symbol kinds} *)

(** The type for kinds of symbols of a translation unit. *)
type symbol_kind =
  | Type
  | Constant
  | Port
  | Component
  | Instance
  | Topology
  | State_machine
  | Module
  | Interface

val string_of_symbol_kind : symbol_kind -> string
(** [string_of_symbol_kind k] is the human-readable name of [k]. *)

(** {1:env Environment} *)

type symbol = { kind : symbol_kind; loc : Ast.loc; full_name : string }
(** The type for definitions. [full_name] is the name qualified by all its
    modules. *)

(** The type for the definitions of types. *)
type type_def =
  | Abstract_def
  | Alias_def of Ast.type_name Ast.node  (** The type that it aliases. *)
  | Array_def of Ast.def_array
  | Enum_def of Ast.def_enum
  | Struct_def of Ast.def_struct

type tu_env = {
  symbols : symbol list Check_env.SMap.t;
      (** The definitions of each name, innermost first. Definitions of
          different kinds can share a name. *)
  modules : tu_env Check_env.SMap.t;
      (** The scopes of the modules, components and state machines, by name. *)
  components : Ast.def_component Check_env.SMap.t;
  port_defs : Ast.def_port Check_env.SMap.t;
  interfaces : Ast.def_interface Check_env.SMap.t;
  topologies : Ast.def_topology Check_env.SMap.t;
  instances : Ast.def_component_instance Check_env.SMap.t;
  state_machines : Ast.def_state_machine Check_env.SMap.t;
  constants : Ast.def_constant Check_env.SMap.t;
  types : type_def Check_env.SMap.t;  (** The definitions of the types. *)
  enums : Ast.def_enum Check_env.SMap.t;
  root : tu_env option;
      (** The top level that absolute names start from, or [None] if this is the
          top level. *)
}
(** The type for symbol environments of a translation unit. *)

val build_tu_env : Ast.module_member Ast.node Ast.annotated list -> tu_env
(** [build_tu_env members] is the environment of the definitions of [members],
    once {!merge_modules} merges them. *)

val type_def : Ast.module_member -> (Ast.ident Ast.node * type_def) option
(** [type_def m] is the name and the definition of the type that [m] defines, if
    it defines one. *)

val defs :
  ('a -> Ast.module_member option) ->
  'a Ast.node Ast.annotated list ->
  Ast.module_member Ast.node Ast.annotated list
(** [defs def members] is the definitions that [def] finds in [members]. *)

val opt : ('a -> 'b list) -> 'a option -> 'b list
(** [opt f x] is [f v] if [x] is [Some v], and [[]] otherwise. *)

val each : ('a -> 'b list) -> 'a Ast.node Ast.annotated list -> 'b list
(** [each f l] is [f] of the data of each element of [l], concatenated. *)

val component_def : Ast.component_member -> Ast.module_member option
(** [component_def m] is the definition [m] of a component scope, as a module
    member, if [m] is one. *)

val state_machine_def : Ast.state_machine_member -> Ast.module_member option
(** [state_machine_def m] is the definition [m] of a state machine scope, as a
    module member, if [m] is one. *)

val enter_module : tu_env -> string -> tu_env
(** [enter_module env name] is the environment inside module [name] of [env], on
    top of [env]. It is [env] if there is no such module. *)

val in_scopes :
  (scope:Check_env.scope -> tu_env -> Ast.module_member Ast.node -> 'a list) ->
  scope:Check_env.scope ->
  tu_env ->
  Ast.module_member Ast.node Ast.annotated list ->
  'a list
(** [in_scopes f ~scope env members] is [f ~scope env m] for each member [m] of
    [members] and, after a member that opens a module, a component or a state
    machine, [in_scopes] of the definitions of that scope, in source order.
    [env] and [scope] are those of the scope of [m]: [scope] is the one given,
    then the scopes inside it that enclose [m]. *)

val qualified : Check_env.scope -> string -> string
(** [qualified scope name] is the qualified name of the definition [name] in
    [scope]. *)

val merge_modules :
  Ast.module_member Ast.node Ast.annotated list ->
  Ast.module_member Ast.node Ast.annotated list
(** [merge_modules members] is [members] with the members of each module that is
    opened several times under its first occurrence. *)

(** {1:resolve Symbol resolution} *)

val find :
  tu_env ->
  (tu_env -> 'a Check_env.SMap.t) ->
  Ast.qual_ident ->
  (tu_env * 'a) option
(** [find env field qi] is the definition of [qi] in the maps that [field]
    selects, with the environment to resolve the names that it uses. *)

val symbol : ?want:symbol_kind list -> tu_env -> Ast.qual_ident -> symbol option
(** [symbol ~want env qi] is the innermost definition of [qi] whose kind is in
    [want], or else its innermost definition. *)

val resolve_symbol :
  ?want:symbol_kind list ->
  tu_env ->
  Ast.qual_ident ->
  (symbol_kind * Ast.loc) option
(** [resolve_symbol ~want env qi] is the kind and location of
    [symbol ~want env qi]. *)

val check_symbol_as_type :
  scope:Check_env.scope ->
  tu_env ->
  Ast.qual_ident Ast.node ->
  Check_env.diagnostic list
(** [check_symbol_as_type ~scope env qi] checks that [qi] is defined, as a type.
*)

val check_symbol_as_topology :
  scope:Check_env.scope ->
  tu_env ->
  Ast.qual_ident Ast.node ->
  Check_env.diagnostic list
(** [check_symbol_as_topology ~scope env qi] checks that [qi] resolves to a
    topology. *)

val check_symbol_as_port :
  scope:Check_env.scope ->
  tu_env ->
  Ast.qual_ident Ast.node ->
  Check_env.diagnostic list
(** [check_symbol_as_port ~scope env qi] checks that [qi] resolves to a port. *)

val check_symbol_as_state_machine :
  scope:Check_env.scope ->
  tu_env ->
  Ast.qual_ident Ast.node ->
  Check_env.diagnostic list
(** [check_symbol_as_state_machine ~scope env qi] checks that [qi] resolves to a
    state machine. *)

val check_symbol_as_interface :
  scope:Check_env.scope ->
  tu_env ->
  Ast.qual_ident Ast.node ->
  Check_env.diagnostic list
(** [check_symbol_as_interface ~scope env qi] checks that [qi] resolves to a
    port interface. *)

val check_symbol_as_instance :
  scope:Check_env.scope ->
  tu_env ->
  Ast.qual_ident Ast.node ->
  Check_env.diagnostic list
(** [check_symbol_as_instance ~scope env qi] checks that [qi] resolves to a
    component instance, or to a topology used as one. *)

val check_type_name :
  scope:Check_env.scope ->
  tu_env ->
  Ast.type_name Ast.node ->
  Check_env.diagnostic list
(** [check_type_name ~scope env tn] checks that the type name [tn] refers to a
    valid type in the environment. *)

val check_names :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  Check_env.diagnostic list
(** [check_names ~scope env e] checks that each name that [e] uses is defined in
    [env], the type names of its [sizeof] expressions included. *)

val check_size_names :
  scope:Check_env.scope ->
  tu_env ->
  Ast.type_name Ast.node ->
  Check_env.diagnostic list
(** [check_size_names ~scope env tn] is {!check_names} of the size of [tn], if
    it is a string type with a size. *)

(** {1:eval Expression evaluation} *)

(** The type for values of constant expressions. *)
type eval_result =
  | Int of int
  | Float of float
  | String of string
  | Bool of bool
  | Enum of { name : string; at : Ast.loc; value : int }
      (** A constant of the enum named [name] and defined at [at]. *)
  | Array of eval_result list
  | Struct of (string * eval_result) list
  | Unknown  (** A value that cannot be computed. *)

val enum_has_constant : Ast.def_enum -> string -> bool
(** [enum_has_constant e name] is [true] iff [e] has a constant [name]. *)

val in_enum : Ast.def_enum -> Ast.expr Ast.node -> Ast.expr Ast.node
(** [in_enum e x] is the expression [x] of the body of [e], where each name of a
    constant of [e] is qualified by [e]: in the body of an enum, the name of one
    of its constants refers to it. *)

val eval_expr :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  eval_result * Check_env.diagnostic list
(** [eval_expr ~scope env e] is the value of the constant expression [e] in
    [env], with its diagnostics. An enum constant in the value is its integer
    value. *)

val eval_typed :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  eval_result * Check_env.diagnostic list
(** [eval_typed] is {!eval_expr} with the enum constants in the value kept. *)

val check_expr :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  Check_env.diagnostic list
(** [check_expr ~scope env e] checks an expression for type errors. *)

val check_numeric_expr :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  string ->
  Check_env.diagnostic list
(** [check_numeric_expr ~scope env e what] checks that [e] evaluates to a
    numeric value. [what] describes the context for error messages. *)

val check_nonneg_id :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  string ->
  Check_env.diagnostic list
(** [check_nonneg_id ~scope env e what] checks that [e] evaluates to a
    non-negative integer. *)

val check_array_expr :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  Check_env.diagnostic list
(** [check_array_expr ~scope env e] is the diagnostics of the evaluation of [e]
    in [env], or an error alone if [e] is the empty array expression. *)

val check_default :
  scope:Check_env.scope ->
  tu_env ->
  type_def ->
  Ast.expr Ast.node ->
  Check_env.diagnostic list
(** [check_default ~scope env def e] checks that the value of [e] converts to
    the type that [def] defines in [env], as its default. *)

val check_converts :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  Ast.type_name Ast.node ->
  Check_env.diagnostic list
(** [check_converts ~scope env e tn] checks the expression [e], as {!check_expr}
    does, and that its value converts to the type [tn] in [env]. *)

val displayable : tu_env -> Ast.type_name -> bool
(** [displayable env tn] is [true] iff the type [tn] of [env] is displayable: no
    abstract type is part of it. *)

val check_struct_expr_dupes :
  scope:Check_env.scope -> Ast.expr Ast.node -> Check_env.diagnostic list
(** [check_struct_expr_dupes ~scope e] checks for duplicate member names in a
    struct expression. *)

(** {1:types Types} *)

val resolve_alias : tu_env -> Ast.type_name -> Ast.type_name
(** [resolve_alias env tn] is [tn] with type aliases followed. *)

val int_type : Ast.type_int -> [ `Signed | `Unsigned ] * int
(** [int_type k] is the signedness and the width in bits of the integer type
    [k]. *)

val numeric : Ast.type_name -> ([ `Signed | `Unsigned | `Float ] * int) option
(** [numeric tn] is the kind and the width in bits of [tn], if it is a numeric
    type. *)

val is_integer_type : Ast.type_name -> bool
(** [is_integer_type tn] is [true] if [tn] is an integer type. *)

val is_integer_type_resolved : tu_env -> Ast.type_name Ast.node -> bool
(** [is_integer_type_resolved env tn] is [true] if [tn] resolves to an integer
    type, following type aliases. *)

(** {1:format Format strings} *)

val check_format :
  scope:Check_env.scope ->
  tu_env ->
  string Ast.node ->
  Ast.type_name Ast.node list ->
  Check_env.diagnostic list
(** [check_format ~scope env fmt args] checks that the format string [fmt] has
    one replacement field for each type of [args], in [env], and that each field
    fits its type. *)

(** {1:lookup Component lookup} *)

val component : tu_env -> Ast.qual_ident Ast.node -> Ast.def_component option
(** [component env qi] is the component that [qi] names in [env], as {!find}
    resolves it. *)

val interface : tu_env -> Ast.qual_ident -> Ast.def_interface option
(** [interface env qi] is the port interface that [qi] names in [env], as
    {!find} resolves it. *)
