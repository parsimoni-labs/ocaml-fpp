(** Environments of translation-unit checks.

    [Check_tu_env] holds the symbol environment of a translation unit, symbol
    resolution and constant evaluation, which the translation-unit check modules
    share. This module is internal to the [fpp] library.

    {1:kinds Symbol kinds} *)

type group = Ast.group
(** The type for the name groups: a use looks its name up in one of them, and a
    name is defined once in each. *)

(** The type for kinds of symbols of a translation unit. *)
type symbol_kind =
  | Type
  | Constant  (** A constant or the constant of an enum. *)
  | Port
  | Component
  | Instance
  | Topology
  | State_machine
  | Module
  | Interface
  | Template
  | System

val string_of_symbol_kind : symbol_kind -> string
(** [string_of_symbol_kind k] is the human-readable name of [k]. *)

val use_group : symbol_kind -> group
(** [use_group k] is the name group that a use of a symbol of kind [k] looks its
    name up in. Raises [Invalid_argument] on {!constructor-Module}: a module has
    no use. *)

(** {1:env Environment} *)

(** The type for the definitions of types. *)
type type_def =
  | Abstract_def
  | Alias_def of Ast.type_name Ast.node  (** The type that it aliases. *)
  | Array_def of Ast.def_array
  | Enum_def of Ast.def_enum
  | Struct_def of Ast.def_struct

(** The type for definitions. *)
type def =
  | Type_def of type_def
  | Constant_def of Ast.def_constant
  | Enum_constant_def of Ast.def_enum * Ast.def_enum_constant
  | Port_def of Ast.def_port
  | Component_def of Ast.def_component
  | Instance_def of Ast.def_component_instance
  | Topology_def of Ast.def_topology
  | State_machine_def of Ast.def_state_machine
  | Module_def
  | Interface_def of Ast.def_interface
  | Template_def of Ast.def_module_template
  | System_def of Ast.def_system

type scope
(** The type for the definitions of a scope. *)

type symbol = {
  name : string list;  (** The qualified name, outermost first. *)
  loc : Ast.loc;  (** The location of the name in the definition. *)
  def : def;
  members : scope option;
      (** The definitions of its body, if it has one: a module, a component, a
          state machine or an enum. *)
}
(** The type for symbols. *)

val kind : symbol -> symbol_kind
(** [kind s] is the kind of [s]. An enum is a type. *)

val full_name : symbol -> string
(** [full_name s] is the qualified name of [s], with dots. *)

val unqualified_name : symbol -> string
(** [unqualified_name s] is the last identifier of the qualified name of [s],
    the name of its definition. *)

val groups : def -> group list
(** [groups d] is the name groups that [d] is in, as fpp-check puts it: a module
    is in all but [`System]. *)

val definition : Ast.module_member -> (Ast.ident Ast.node * def) option
(** [definition m] is the name and the definition that [m] defines, if it
    defines one. *)

type tu_env
(** The type for the environments of a point of a translation unit: the scopes
    around it. *)

val build_tu_env : Ast.module_member Ast.node Ast.annotated list -> tu_env
(** [build_tu_env members] is the environment at the top level of [members],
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

val state_enum : Ast.def_state_machine -> Ast.def_enum
(** [state_enum sm] is the enum [State] that the state machine [sm] defines when
    it has a body: [__FPRIME_UNINITIALIZED], then its leaf states in the order
    of their names, each named by its path with [_]. *)

val state_machine_def : Ast.state_machine_member -> Ast.module_member option
(** [state_machine_def m] is the definition [m] of a state machine scope, as a
    module member, if [m] is one. *)

val enter_module : tu_env -> string -> tu_env
(** [enter_module env name] is the environment inside the body of the definition
    [name] of the innermost scope of [env]. It is [env] if there is no such
    body. *)

val enter_path : tu_env -> string list -> tu_env
(** [enter_path env path] is {!enter_module} of each name of [path] in turn,
    stopping at the first name without a body. *)

val body :
  scope:Check_env.scope ->
  tu_env ->
  Ast.module_member ->
  (Check_env.scope * tu_env * Ast.module_member Ast.node Ast.annotated list)
  option
(** [body ~scope env m] is the scope, the environment and the definitions of the
    body of [m] in the scope [scope] of [env], if [m] opens a module, a
    component or a state machine. *)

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

val state_machines :
  Ast.module_member Ast.node Ast.annotated list ->
  (string * Ast.def_state_machine) list
(** [state_machines members] is each state machine that [members] define, in
    their modules and their components, with its full name, in source order: the
    state machines whose bodies {!in_scopes} enters. *)

val merge_modules :
  Ast.module_member Ast.node Ast.annotated list ->
  Ast.module_member Ast.node Ast.annotated list
(** [merge_modules members] is [members] with the members of each module that is
    opened several times under its first occurrence. *)

(** {1:resolve Symbol resolution} *)

(** The type for the resolution of a name. *)
type resolution =
  | Found of tu_env * symbol
      (** The definition, with the environment around it, where the names that
          it uses resolve. *)
  | Undefined
  | Not_qualifier of symbol
      (** A qualifier names [symbol], which has no body. *)

val resolve : group -> tu_env -> Ast.qual_ident -> resolution
(** [resolve g env qi] is what [qi] names in the name group [g] of [env], as the
    FPP specification resolves it: an identifier names the innermost definition
    of [g], an absolute name a definition of the top level, and in [q.x], [q]
    names a definition of [g] whose body defines [x] in [g]. *)

val named : group -> tu_env -> string list -> (tu_env * symbol) option
(** [named g env name] is the definition in [g] whose qualified name is [name],
    in the model of [env], with the environment around it. Unlike a use, the
    name is not resolved: each module, component, state machine or enum of
    [name] is the one of that name. *)

val find : group -> tu_env -> Ast.qual_ident -> (tu_env * symbol) option
(** [find g env qi] is the definition that {!resolve} finds, if any. *)

val symbol : group -> tu_env -> Ast.qual_ident -> symbol option
(** [symbol g env qi] is the symbol of [find g env qi]. *)

val full_name_of : symbol_kind -> tu_env -> Ast.qual_ident -> string option
(** [full_name_of kind env qi] is the full name of the definition that the use
    [qi] of kind [kind] names in [env], if it names one of that kind. *)

val type_definition : tu_env -> Ast.qual_ident -> (tu_env * type_def) option
(** [type_definition env qi] is the type definition of [find `Type env qi], if
    it is one. *)

val article : string -> string
(** [article word] is the indefinite article of [word]: ["an"] before a vowel,
    ["a"] otherwise. *)

val pp_type_name : Ast.type_name Fmt.t
(** [pp_type_name] prints a type name in a diagnostic, as fpp-check does: a
    string type is [string], whatever its size. *)

val check_symbol_as :
  symbol_kind ->
  scope:Check_env.scope ->
  tu_env ->
  Ast.qual_ident Ast.node ->
  Check_env.diagnostic list
(** [check_symbol_as kind ~scope env qi] checks that [qi] resolves to a symbol
    of kind [kind]; a component instance can also be a topology. *)

val check_names :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  Check_env.diagnostic list
(** [check_names ~scope env e] checks that each name that [e] uses is defined in
    [env], the type names of its [sizeof] expressions included. *)

val check_type_names :
  scope:Check_env.scope ->
  tu_env ->
  Ast.type_name Ast.node ->
  Check_env.diagnostic list
(** [check_type_names ~scope env tn] checks that [tn] names a type, if it is a
    qualified name, then {!check_names} of its size, if it is a string type with
    a size. *)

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

val int_of_value : eval_result -> int option
(** [int_of_value v] is the integer that fpp-check converts [v] to: an integer
    or an enum constant is its value, and a floating-point value is truncated
    toward zero into the range of a 32-bit signed integer, NaN being [0], as
    Java casts a [double] to an [int]. It is [None] for another value. *)

val max_int32 : int
(** [max_int32] is the largest 32-bit signed integer, the largest size that
    fpp-check accepts. *)

val invalid_integer :
  scope:Check_env.scope ->
  Ast.loc ->
  string ->
  string ->
  Check_env.diagnostic list
(** [invalid_integer ~scope loc value reason] is fpp-check's error at [loc] that
    the value there, whose decimal digits are [value], is an invalid integer
    value, for [reason]. *)

val eval_array_size :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  string ->
  int option * Check_env.diagnostic list
(** [eval_array_size ~scope env e what] is the value of [e] in [env], the size
    [what] of an array type, of a struct member or of a port array, with the
    diagnostics of its evaluation and the error that it is not a positive 32-bit
    integer, as fpp-check requires. The value is [None] when there is one. *)

val port_size : tu_env -> Ast.port_instance_general -> int option
(** [port_size env g] is the number of ports of [g], defined in [env]: [1]
    without a size, [None] when its size is not one, as {!eval_array_size} says.
*)

val eval_typed :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  eval_result * Check_env.diagnostic list
(** [eval_typed] is {!eval_expr} with the enum constants in the value kept. *)

val enum_rep : Ast.def_enum -> Ast.type_name
(** [enum_rep e] is the representation type of [e]: [I32] when it gives none, as
    the FPP specification says. *)

type next_id
(** The type for the identifier of a member of a sequence that gives none: the
    one after that of the member before it, from [0], as the FPP spec gives the
    default identifier of an event, a packet or another dictionary member, and
    the value of an enumerated constant without an expression. *)

val first_id : next_id
(** [first_id] is the {!next_id} of the first member of a sequence: [0]. *)

val identifier : next_id -> int option option -> int option * next_id
(** [identifier next given] is the identifier of a member of a sequence that
    gives [given] and comes where the identifier is [next] if it gives none, and
    the {!next_id} of the member after it. It is the value that it gives, [None]
    when this has no value, or the one of [next]; that after it is [None] when
    it has none. *)

val enum_values :
  scope:Check_env.scope ->
  tu_env ->
  Ast.def_enum ->
  (Ast.def_enum_constant * int option) Seq.t
(** [enum_values ~scope env e] is each constant of [e], defined in [env], in its
    order, with its value: the {!identifier} that its expression gives. A value
    is [None] when it is not known. Each value is computed when the sequence
    reaches it. *)

val check_numeric :
  scope:Check_env.scope ->
  Ast.loc ->
  string ->
  eval_result ->
  Check_env.diagnostic list
(** [check_numeric ~scope loc what v] is the error at [loc] that [what], whose
    value is [v], is not a number, if [v] is a Boolean, a string, an array or a
    struct. *)

val eval_numeric :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  string ->
  int option * Check_env.diagnostic list
(** [eval_numeric ~scope env e what] is {!int_of_value} of the value of [e] in
    [env], the [what], with the diagnostics of its evaluation, then
    {!check_numeric} of its value: fpp-check's integer value of a priority or a
    CPU. The value is [None] when there is a diagnostic, and so it is for each
    [eval_] function below. *)

val eval_int32 :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  string ->
  int option * Check_env.diagnostic list
(** [eval_int32 ~scope env e what] is {!eval_numeric}, with the error that its
    value is outside the range of a 32-bit signed integer: fpp-check's int value
    of an init phase. *)

val eval_id :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  string ->
  int option * Check_env.diagnostic list
(** [eval_id ~scope env e what] is {!eval_numeric}, with the error that its
    value is negative: fpp-check's nonnegative integer value of an identifier, a
    base ID, a queue size or a stack size. *)

val eval_nonneg_int32 :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  string ->
  int option * Check_env.diagnostic list
(** [eval_nonneg_int32 ~scope env e what] is {!eval_int32}, with the error that
    its value is negative: fpp-check's nonnegative int value of a port number, a
    packet group and a throttle count. *)

val eval_string_size :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  string ->
  int option * Check_env.diagnostic list
(** [eval_string_size ~scope env e what] is {!eval_numeric} of the size [e] of a
    string type, with {!check_string_size} of its value. *)

val eval_constant : tu_env -> Ast.def_constant -> eval_result
(** [eval_constant env c] is the value of the constant [c], defined in [env], of
    its type if it has one. Its errors are those of its definition. *)

val eval_identifier :
  scope:Check_env.scope ->
  tu_env ->
  next_id ->
  Ast.expr Ast.node option ->
  string ->
  (int option * next_id) * Check_env.diagnostic list
(** [eval_identifier ~scope env next e what] is the {!identifier} of a member
    that gives the identifier [e], the [what], with {!eval_id} of [e], and its
    diagnostics. *)

val check_numeric_expr :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  string ->
  Check_env.diagnostic list
(** [check_numeric_expr ~scope env e what] is the diagnostics of
    {!eval_numeric}. *)

val check_nonneg_id :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  string ->
  Check_env.diagnostic list
(** [check_nonneg_id ~scope env e what] is the diagnostics of {!eval_id}. *)

val eval_constant_value :
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  eval_result * Check_env.diagnostic list
(** [eval_constant_value ~scope env e] is {!eval_typed} of the value [e] of a
    constant definition, with an error alone if [e] is the empty array
    expression. *)

val check_value_converts :
  ?parameter:string ->
  scope:Check_env.scope ->
  tu_env ->
  Ast.expr Ast.node ->
  eval_result ->
  [ `Type of Ast.type_name | `Struct of (string * Ast.type_name) list ] ->
  Check_env.diagnostic list
(** [check_value_converts ~scope env e v target] is the error that [v], the
    value of [e], does not convert to [target], if it does not: [`Type tn], the
    type [tn] of [env], or [`Struct ms], the anonymous struct type whose members
    are [ms], each name with its type. The type is named as fpp-check names it:
    a value whose type is not known converts, and no other value converts to an
    abstract type. With [~parameter], [e] is the argument of the template
    parameter [parameter], which the error names. *)

val check_string_size :
  scope:Check_env.scope -> Ast.expr Ast.node -> int -> Check_env.diagnostic list
(** [check_string_size ~scope e n] is the error at [e] that [n] is not a string
    size, from [0] to {!max_int32}. *)

val displayable : tu_env -> Ast.type_name -> bool
(** [displayable env tn] is [true] iff the type [tn] of [env] is displayable: no
    abstract type is part of it. *)

val check_struct_expr_dupes :
  scope:Check_env.scope -> Ast.expr Ast.node -> Check_env.diagnostic list
(** [check_struct_expr_dupes ~scope e] checks for duplicate member names in a
    struct expression. *)

(** {1:types Types} *)

val resolve_alias : tu_env -> Ast.type_name -> tu_env * Ast.type_name
(** [resolve_alias env tn] is [tn], used in [env], with its type aliases
    followed, and the scope where the result is used. It stops at a name that
    names no type, and at an alias whose target it has already followed, in a
    cycle. *)

val int_type : Ast.type_int -> [ `Signed | `Unsigned ] * int
(** [int_type k] is the signedness and the width in bits of the integer type
    [k]. *)

val numeric : Ast.type_name -> ([ `Signed | `Unsigned | `Float ] * int) option
(** [numeric tn] is the kind and the width in bits of [tn], if it is a numeric
    type. *)

(** The type for what a type name stands for once its aliases are followed. *)
type underlying =
  | Primitive of Ast.type_name
      (** A Boolean, integer, floating-point or string type. *)
  | Defined of { env : tu_env; name : string list; def : type_def }
      (** The definition [def] of an abstract, array, enum or struct type, by
          its full name, and the scopes around it. *)
  | Unknown_type
      (** A name that names no type, an alias in a cycle of aliases, or a
          definition being visited. *)

val underlying_type :
  visited:string list list -> tu_env -> Ast.type_name -> underlying
(** [underlying_type ~visited env tn] is what [tn], used in [env], stands for
    once {!resolve_alias} follows its aliases. A definition whose full name is
    in [visited] is {!Unknown_type}, so that a walk of the types that a type
    contains stops on a type that contains itself. *)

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

val interface_ports :
  tu_env ->
  Ast.qual_ident ->
  (tu_env * Ast.spec_port_instance Ast.node Ast.annotated) list
(** [interface_ports env qi] is the port instances of the interface that [qi]
    names in [env] and of the interfaces that it imports, at any depth, in their
    order, each with the scopes around its interface, where its names resolve.
    An interface that imports itself, directly or not, adds nothing the second
    time. *)
