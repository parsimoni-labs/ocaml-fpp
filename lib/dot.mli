(** Graphviz rendering.

    [Dot] formats FPP state machines and topologies as Graphviz DOT digraphs. A
    state machine becomes a diagram of its states and transitions, a topology a
    diagram of its instances and connections. [dot -Tsvg -o out.svg] renders the
    result. *)

val pp : Ast.def_state_machine Fmt.t
(** [pp] formats a state machine as a DOT digraph. It formats nothing for a
    state machine with no body. *)

val pp_topology : Ast.translation_unit -> Ast.def_topology Fmt.t
(** [pp_topology tu] formats a topology of [tu], its imports resolved, as a DOT
    digraph. It has one edge per connection of the direct graphs other than
    [Dataflow], and one node per instance that these connections reach. Pattern
    connections are not drawn. Each imported topology is a cluster. *)
