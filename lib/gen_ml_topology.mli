(** The plan of the OCaml code of topologies.

    [Gen_ml_topology] decides, from the expansions of FPP topologies by
    {!Topology}, every module, call, binding and term of the OCaml code that
    {!Gen_ml} prints: a leaf instance is a module alias, an instance with output
    connections a functor application, an unresolved component parameter a
    Cmdliner term, and each connection group a lazy binding. The plan names
    everything by its OCaml spelling. This module is internal to the [fpp]
    library. *)

(** {1:instances Instances} *)

(** The type for the values of the constructor of an instance. *)
type value =
  | Unit  (** The constructor returns [unit], for [start]. *)
  | T
      (** The constructor returns a value of the abstract type of the module. *)

(** The type for the definitions of the module of an instance. *)
type definition =
  | Given  (** The module is the component, which the code does not define. *)
  | Alias of string  (** The module is an alias of the component path. *)
  | Apply of string * string list
      (** The module is the functor applied to the modules of its dependencies.
      *)

(** The type for the signatures of the module of an instance in an interface. *)
type signature =
  | Undeclared  (** The interface does not declare the module. *)
  | Alias_of of string  (** The module is an alias of the path. *)
  | Named  (** The module has the module type named after it. *)
  | Path of string  (** The module has the module type of the path. *)
  | Sig of { abstract_t : bool; vals : (string * string) list }
      (** The module has an abstract type, if [abstract_t], and the values
          [vals], each with its type. *)

(** The type for the arguments of a call. *)
type arg =
  | Labelled of string * string  (** [~l:code] *)
  | Optional of string * string  (** [?l:code] *)
  | Positional of string  (** [code] *)

type instance = {
  full : string;  (** The full FPP name of the instance. *)
  module_ : string;  (** The OCaml module of the instance. *)
  var : string;  (** The OCaml variable of the value of the instance. *)
  definition : definition;
  signature : signature;
  constructor : string;  (** The function of the module that makes the value. *)
  sync : bool;  (** [true] iff the constructor returns its value directly. *)
  value : value;
  args : arg list;  (** The arguments of the constructor, never empty. *)
}
(** The type for the instances that generate code. *)

(** {1:groups Groups} *)

type step = { binder : string; instance : instance }
(** The type for the bindings [let binder = call] of a group. *)

(** The type for what a group binding returns. *)
type result =
  | Last of instance  (** The value of the call of its last instance. *)
  | Tuple of instance list
      (** The values of the instances that later groups take. *)

(** The type for the bodies of a group binding. *)
type body =
  | Call  (** The call of its only instance. *)
  | Chain of { import : (string * string list) option; steps : step list }
      (** The values [vs] of the group [g] of [import = Some (g, vs)], then the
          bindings [steps]. *)

type group = { name : string; body : body; result : result }
(** The type for the lazy bindings of the connection groups of a topology. *)

type topology = {
  name : string;  (** The FPP name of the topology. *)
  module_ : string;  (** The OCaml module of the topology. *)
  instances : instance list;  (** In dependency order. *)
  groups : group list;
  let_syntax : bool;  (** [true] iff a group binds with [let*]. *)
}
(** The type for the topologies that generate code. *)

(** {1:terms Terms} *)

(** The type for the command-line specifications of a parameter. *)
type arg_spec =
  | Switch  (** A flag, [false] when absent. *)
  | Default of { conv : string; default : string }
      (** An option of the converter [conv] with the default [default]. *)
  | Required of { conv : string }  (** An option of the converter [conv]. *)

(** The type for the sources of the value of a term. *)
type source =
  | External of { home : string; key : string }
      (** The term [home.key] of the module that implements the instance. *)
  | Flag of { doc : string; flag : string; spec : arg_spec }
      (** A term read from the command line under [flag]. *)

type term = { binding : string; source : source }
(** The type for the terms that the parameters of instances are bound to. *)

(** {1:plan Plan} *)

type t = {
  module_types : (string * string) list;
      (** The module type [X = P] of each instance [X] whose component has
          interface ports and imports the interface [P], once each. *)
  terms : term list;
  topologies : topology list;
      (** The topologies that generate code: those with an instance whose
          component is not named [Runtime]. *)
}
(** The type for topologies generated together. *)

val v :
  Ast.translation_unit ->
  (Ast.def_topology * string) list ->
  (t, Check.diagnostic list) Stdlib.result
(** [v tu defs] is the topologies [defs] of [tu], each with its OCaml module,
    generated together, or why they cannot be generated: each instance whose
    component is not defined, then each instance that depends on a Runtime
    instance or on itself, then, among those that FPP accepts, each instance
    whose variable is spelt as that of one before it, then each value that they
    bind to the same name as one before it, or as an instance or a group binding
    of a topology, then each override [instance i(p = v)] whose [p] is no
    parameter of the component of [i] nor a formal of its constructor port, or
    that OCaml cannot write in the type of [p], then each instance whose
    component is in a module that the module of an instance before it hides. An
    instance is named after its own name, or after its full name, its parts
    joined by [_], where another instance has an own name that is spelt the same
    in OCaml. The values bound are the terms of the parameters that are not
    optional and that no override or init spec sets, and the arguments that
    Runtime instances give, once each. A value is bound to its own name in snake
    case, or to the names of its instance and its own, joined by [_], where
    another of them has a name that is spelt the same in OCaml. *)

val pp : t Fmt.t
(** [pp] formats the structure of a plan, for tests and debugging.
    {!Gen_ml.pp_ml} formats the code that it plans. *)
