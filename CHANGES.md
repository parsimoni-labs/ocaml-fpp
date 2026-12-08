## v0.1.0

First release.

- `ofpp check`: report the errors that the upstream `fpp-check` reports,
  in agreement with every test of its suite, and seven warning-level
  analyses that `--warning` and `--error` control.
- `ofpp dot`: Graphviz diagrams of state machines and topologies, as DOT
  text or rendered through `dot`.
- `ofpp fpv`: topologies as the JSON of fprime-visual.
- `ofpp to-ml`: OCaml modules from state machines, and from topologies
  with a MirageOS entry point.
- The `fpp` library, which gives the parser, the checks and the generators
  to OCaml programs.
