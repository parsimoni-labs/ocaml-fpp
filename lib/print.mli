(** FPP source printer.

    The printers write an {!Ast} back as FPP source that [Fpp.parse_string]
    reads to the same tree, locations aside (see {!Noloc}), and that the
    reference tools accept when the tree came from a file they accept.

    The layout follows [fpp-to-fpp]: two-space indentation, one member per line,
    a blank line between two members of a module, component, interface, topology
    or state machine. A pre-annotation is printed as [@ text] on its own line,
    the first post-annotation as [@< text] at the end of the line of its element
    and the others on the lines below. [#] comments are not in the tree and are
    not printed.

    An identifier that is a keyword is escaped as [$name]. An operand is
    parenthesised only where its precedence requires it, which never happens for
    a parsed tree, whose parentheses are {!Ast.Paren} nodes. *)

val pp_ident : Ast.ident Fmt.t
(** [pp_ident] prints an identifier, as [$x] if [x] is a keyword. *)

val pp_qual_ident : Ast.qual_ident Fmt.t
(** [pp_qual_ident] prints a dot-separated qualified identifier. *)

val pp_string_literal : string Fmt.t
(** [pp_string_literal] prints a string literal. A string with a newline is
    printed verbatim between triple quotes, which the lexer and the reference
    tools read as the original text of a triple-quoted string; it is printed on
    one line with escaped newlines instead if it contains a carriage return or
    three quotes in a row or ends with a quote. Any other string is printed
    between double quotes, with a backslash before each quote and backslash. *)

val pp_expr : Ast.expr Fmt.t
(** [pp_expr] prints an expression on one line. *)

val pp_type_name : Ast.type_name Fmt.t
(** [pp_type_name] prints a type name. *)

val pp_module_member : Ast.module_member Ast.node Ast.annotated Fmt.t
(** [pp_module_member] prints a module member and its annotations, without a
    final newline. *)

val pp_component_member : Ast.component_member Ast.node Ast.annotated Fmt.t
(** [pp_component_member] prints a component member and its annotations, without
    a final newline. *)

val pp_topology_member : Ast.topology_member Ast.node Ast.annotated Fmt.t
(** [pp_topology_member] prints a topology member and its annotations, without a
    final newline. *)

val pp_topology_members : Ast.topology_member Ast.node Ast.annotated list Fmt.t
(** [pp_topology_members] prints topology members as the content of a file
    included in a topology, such as a [.fppi] holding a telemetry packet set:
    one member per line, a final newline, nothing for an empty list. *)

val pp_translation_unit : Ast.translation_unit Fmt.t
(** [pp_translation_unit] prints a whole file: one member per line, a final
    newline, nothing for an empty file. *)
