(** Error checks of state machines.

    [Check_core] finds the errors of a state machine body. They run at every
    configuration.

    {b Name resolution.} Duplicate declarations (actions, guards, signals,
    states, choices, constants, types) and undefined references. When a name
    exists in another namespace, the message says so, for example for a guard
    name where an action is expected.

    {b Structure.} Missing or duplicate initial transitions, at the state
    machine and the nested-state level, duplicate signal handlers in one state,
    unreachable states and choices, and choice cycles.

    {b Scope.} Initial transitions must target states or choices of the same
    scope. They cannot cross a nesting boundary.

    {b Type safety.} Undefined type and constant references, and mismatched
    typed actions and guards in transition contexts. The definitions of the
    state machine are checked like those of any scope, by [Check_def].

    This module is internal to the [fpp] library. *)

val run :
  sm_name:string ->
  sm_loc:Ast.loc ->
  tu_env:Check_tu_env.tu_env ->
  Check_env.env ->
  Ast.state_machine_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [run ~sm_name ~sm_loc ~tu_env env members] is the errors of the state
    machine body [members] in the name environment [env], grouped by check. A
    qualified type name is resolved in the scope [tu_env] of the translation
    unit. *)

val is_builtin_type : string -> bool
(** [is_builtin_type name] is [true] iff [name] is a built-in FPP type. *)

val expr_ident_refs : Ast.expr Ast.node -> Ast.ident Ast.node list
(** [expr_ident_refs e] is the identifiers that [e] refers to. *)
