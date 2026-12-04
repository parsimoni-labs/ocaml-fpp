## v0.1.0

First release.

- `ofpp check`: parse FPP files and check them with the errors of the
  upstream `fpp-check` (definitions, names, types and constants,
  components, instances, topologies, state machines), and eight
  warning-level analyses that `--warning` and `--error` control.
- `ofpp dot`: Graphviz diagrams of state machines and topologies, as DOT
  text or rendered through `dot`.
- `ofpp fpv`: topologies as the JSON of fprime-visual.
- `ofpp to-ml`: OCaml modules from state machines, and from topologies
  with a MirageOS entry point.
- The `fpp` library: the parser, the AST, the checks and the generators.
