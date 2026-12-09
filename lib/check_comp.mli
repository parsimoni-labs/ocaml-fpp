(** Component checks.

    [Check_comp] checks component, port and interface definitions. For a
    component it checks the ports it requires, its member identifiers and
    duplicates, its type references and its special ports. A component or an
    interface has one port instance of each name and one special port of each
    kind, its own and those it imports. This module is internal to the [fpp]
    library. *)

val run :
  scope:Check_env.scope ->
  Check_tu_env.tu_env ->
  Ast.module_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [run ~scope env members] is the diagnostics of the component, port and
    interface definitions of [members]. *)

(** {1:ids Dictionary identifiers} *)

(** The identifiers of a dictionary specifier, relative to the base identifier
    of an instance, or [None] when its value is not known. *)
type ids =
  | Opcode of int option  (** A command. *)
  | Param of { id : int option; set : int option; save : int option }
      (** A parameter, and the opcodes of its set and save commands. *)
  | Id of int option
      (** An event, a telemetry channel, a container or a record. *)

val dictionary :
  (Ast.expr Ast.node -> int option) ->
  Ast.component_member Ast.node Ast.annotated list ->
  (Ast.component_member * ids) list
(** [dictionary eval members] is the dictionary specifiers of [members], in
    order, with their identifiers. An identifier is the value of its expression
    by [eval] or, without one, one more than the one before of its kind, from
    zero. Commands and the set and save commands of parameters share their
    opcodes. *)

val max_id :
  (Ast.expr Ast.node -> int option) ->
  Ast.component_member Ast.node Ast.annotated list ->
  int option
(** [max_id eval members] is the largest identifier of
    [dictionary eval members], or [None] if it has none. *)
