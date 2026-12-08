(** Pieces shared by the [ofpp] subcommands: terminal setup, status marks,
    common arguments and FPP file loading. *)

(** {1 Output} *)

val setup_t : unit Cmdliner.Term.t
(** [setup_t] decides colour, depth and UTF-8 of stdout and stderr once, before
    a command prints; [--color] overrides what the terminal says. *)

val pp_ok : unit Fmt.t
(** [pp_ok] prints the success mark. *)

val pp_err : unit Fmt.t
(** [pp_err] prints the failure mark. *)

val pp_warn : unit Fmt.t
(** [pp_warn] prints the warning mark. *)

val write_file : string -> string -> unit
(** [write_file path text] replaces the contents of [path] with [text]. *)

val write_output : string option -> string -> unit
(** [write_output output text] writes [text] to the file [output] names, or to
    stdout when it is [None]. *)

val one_output : select:string -> string option -> int -> bool
(** [one_output ~select output n] is [true] unless [output] names a file and
    [n], the number of diagrams to write to it, is not [1]; it then prints the
    error on stderr, which names [select], the options that choose a diagram. *)

(** {1 Arguments} *)

val exits : Cmdliner.Cmd.Exit.info list
(** [exits] is the exit statuses of [ofpp] and its subcommands. *)

val files_t : doc:string -> string list Cmdliner.Term.t
(** [files_t ~doc] is the non-empty list of positional FPP files, described by
    [doc]. *)

val output_t : doc:string -> string option Cmdliner.Term.t
(** [output_t ~doc] is the [-o]/[--output] option, described by [doc]. *)

val sm_name_t : doc:string -> string option Cmdliner.Term.t
(** [sm_name_t ~doc] is the [--sm] option naming one state machine, described by
    [doc]. *)

val topology_name_t : string option Cmdliner.Term.t
(** [topology_name_t] is the [--topology] option naming one topology. *)

(** {1 Models} *)

val parse_file : string -> Fpp.Ast.translation_unit option
(** [parse_file file] is the translation unit in [file], with each [include]
    specifier replaced by the file it names, as [fpp-check] reads it. It is
    [None] after printing the parse error on stderr. *)

val parse_files : string list -> (string * Fpp.Ast.translation_unit) list option
(** [parse_files files] is {!val-parse_file} of each of [files], in order. It is
    [None] when one fails to parse, after printing every parse error. *)

val merge : (string * Fpp.Ast.translation_unit) list -> Fpp.Ast.translation_unit
(** [merge per_file] is the translation unit holding the members of every unit
    of [per_file], in order. *)

val model : (string * Fpp.Ast.translation_unit) list -> Fpp.Ast.translation_unit
(** [model per_file] is [merge per_file] with its templates expanded. *)

val state_machines :
  names:string list ->
  Fpp.Ast.translation_unit ->
  Fpp.Ast.def_state_machine list
(** [state_machines ~names tu] are the state machines of [tu], only those called
    one of [names] unless [names] is empty. *)

val topologies :
  names:string list -> Fpp.Ast.translation_unit -> Fpp.Ast.def_topology list
(** [topologies ~names tu] are the topologies of [tu], only those called one of
    [names] unless [names] is empty. *)
