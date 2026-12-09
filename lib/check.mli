(** Static checks of FPP models.

    [Check] reports errors, which always run, and the optional analyses below,
    each at the level that a {!config} gives it. Errors cover redefinitions,
    undefined or misused names, invalid types and constants, component and
    instance rules, topologies, and state machine structure. *)

(** {1:analyses Analyses} *)

(** The type for analyses, each of which {!doc} describes. The unconnected ports
    are those that {!unconnected} reports. *)
type analysis =
  | Coverage
  | Liveness
  | Unused
  | Shadowing
  | Deadlock
  | Unconnected
  | Sync_cycle

val all_analyses : analysis list
(** [all_analyses] is every analysis, in declaration order. *)

val string_of_analysis : analysis -> string
(** [string_of_analysis a] is the full name of [a]. *)

val abbreviation : analysis -> string
(** [abbreviation a] is the first three letters of the full name of [a], which
    name it too. *)

val doc : analysis -> string
(** [doc a] is when [a] warns, such as
    ["an action, a guard or a signal is never used"]. *)

(** {1:levels Levels} *)

(** The type for levels of analyses. *)
type level =
  | Off  (** The analysis does not run. *)
  | Warning  (** The analysis reports warnings. *)
  | Error  (** The analysis reports errors. *)

(** {1:specs Warning and error specs} *)

(** The type for directives of a spec. *)
type directive =
  | Enable of analysis  (** Enable one analysis. *)
  | Disable of analysis  (** Disable one analysis. *)
  | Enable_all  (** Enable every analysis. *)
  | Disable_all  (** Disable every analysis. *)

val parse_spec : string -> (directive list, string) result
(** [parse_spec s] is the directives of the comma-separated spec [s]. Each item
    is an analysis name or abbreviation, or ["all"] or ["A"] for every analysis,
    prefixed with [+] to enable it or [-] to disable it; a bare name enables.
    This is [Error msg] on an unknown name. Examples: ["A"], ["-cov,-liv"],
    ["+coverage,-unused"], ["-all,+deadlock"]. *)

val pp_spec : directive list Fmt.t
(** [pp_spec] formats directives as a spec that {!parse_spec} reads, each
    analysis by its full name. *)

(** {1:config Configuration} *)

type config
(** The type for configurations: the level of each analysis. *)

val default : config
(** [default] is the configuration with every analysis at {!Warning}. *)

val config : warning_spec:directive list -> error_spec:directive list -> config
(** [config ~warning_spec ~error_spec] is {!default} with [warning_spec] turning
    analyses on and off, then [error_spec] raising enabled analyses to {!Error}
    or lowering them back to {!Warning}. An analysis that [warning_spec]
    disables stays {!Off}. *)

val level_of : config -> analysis -> level
(** [level_of config a] is the level of [a] in [config]. *)

(** {1:diagnostics Diagnostics} *)

type scope =
  ([ `Module | `Component | `State_machine | `Topology ] * string) list
(** The type for scopes: the kind and the name of each module, component, state
    machine or topology that encloses a definition, outermost first. The top
    level is [[]]. *)

type diagnostic = {
  severity : [ `Error | `Warning ];
  loc : Ast.loc;
  scope : scope;  (** The scope that the diagnostic is in. *)
  msg : string;
}
(** The type for diagnostics. An error is a violation of the FPP rules; a
    warning is a pattern that may be intended. *)

val state_machine_of : diagnostic -> string option
(** [state_machine_of d] is the name of the state machine that [d] is in, if
    any. *)

val pp_diagnostic : diagnostic Fmt.t
(** [pp_diagnostic] formats a diagnostic as
    [location: severity in SM 'name': msg] in a state machine [name], and as
    [location: severity: msg] elsewhere, the location as {!Ast.pp_loc} formats
    it. *)

(** {1:framework Framework definitions}

    A model uses some definitions of the F Prime framework without naming them:
    the checks require it to define them. *)

val special_port_type : Ast.special_port_kind -> string list
(** [special_port_type k] is the qualified name of the port type of a special
    port of kind [k], such as [["Fw"; "Cmd"]] for [command recv]. *)

val string_length_type : string list
(** [string_length_type] is the qualified name of the type that stores the
    length of a string, [FwSizeStoreType]. *)

val string_size_default : string list
(** [string_size_default] is the qualified name of the constant that is the size
    of a string type with no size, [FW_FIXED_LENGTH_STRING_SIZE]. *)

(** {1:running Running checks} *)

val unconnected : Ast.translation_unit -> (string * string list) list
(** [unconnected tu] is, for each topology of [tu] once its templates are
    expanded, its full name and its unconnected ports, as [fpp-check -u] writes
    them: the qualified name of each port with a direction, of an instance of
    the topology, that no connection, direct or from a pattern, goes from or to.
    The ports are in alphabetical order. *)

val run : config -> Ast.translation_unit -> diagnostic list
(** [run config tu] is the diagnostics of [tu] once its templates are expanded
    (see {!Fpp.expand}): those of its expansions, of its definitions, then of
    each state machine in [tu], its modules and its components. The errors about
    the whole of a state machine are at the location of its definition. *)

val state_machines :
  config -> Ast.translation_unit -> string list -> diagnostic list
(** [state_machines config tu names] is the diagnostics of {!run} that are in a
    state machine whose name is in [names]: those of its body and of its
    definitions, with its names resolved in its enclosing scopes. *)
