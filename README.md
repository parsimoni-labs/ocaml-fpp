# ofpp: an OCaml front-end for FPP

`ofpp` reads [FPP](https://nasa.github.io/fpp/fpp-users-guide.html) models,
the modeling language of NASA's [F Prime](https://nasa.github.io/fprime/)
flight software framework. It checks them and generates OCaml from them. It
also draws their state machines and topologies with Graphviz, and exports
their topologies for
[fprime-visual](https://github.com/fprime-community/fprime-visual). It is a
single native binary with no JVM. Its checker reports the errors of the
upstream `fpp-check` and adds warning-level analyses of its own. It does not
generate C++ or dictionaries; the upstream
[fpp](https://github.com/nasa/fpp) tools do.

**ofpp is not affiliated with or endorsed by NASA or JPL.** It is an
independent project that reads the same `.fpp` files.

## Install

```
opam install fpp
```

This installs the `ofpp` binary and the `fpp` OCaml library. Rendering
images with `ofpp dot -o FILE.svg` also needs Graphviz's `dot` on the
`PATH`.

## A first run

A thermostat, in [doc/Thermostat.fpp](doc/Thermostat.fpp):

<!-- $MDX file=doc/Thermostat.fpp -->
```fpp
state machine Thermostat {
  action startHeating
  action startCooling
  action stopHvac

  guard tooHot
  guard tooCold

  signal tempReading
  signal shutdown

  initial enter Idle

  state Idle {
    on tempReading enter Check
    on shutdown enter Off
  }

  choice Check {
    if tooCold enter Heating \
    else enter CheckHot
  }

  choice CheckHot {
    if tooHot enter Cooling \
    else enter Idle
  }

  state Heating {
    entry do { startHeating }
    on tempReading do { stopHvac } enter Idle
    on shutdown do { stopHvac } enter Off
  }

  state Cooling {
    entry do { startCooling }
    on tempReading do { stopHvac } enter Idle
    on shutdown do { stopHvac } enter Off
  }

  state Off
}
```

`ofpp check` accepts it, with three warnings about the final state `Off`:

<!-- $MDX dir=doc,set-LC_ALL=C.UTF-8,set-COLUMNS=80 -->
```sh
$ ofpp check Thermostat.fpp
╭───┬─────────────────────┬────────────┬─────────────────────────────────────╮
│   │ Location            │ SM         │ Warning                             │
├───┼─────────────────────┼────────────┼─────────────────────────────────────┤
│ ! │ Thermostat.fpp:41:9 │ Thermostat │ signal 'shutdown' not handled in    │
│   │                     │            │ state 'Off'                         │
│ ! │ Thermostat.fpp:41:9 │ Thermostat │ signal 'tempReading' not handled in │
│   │                     │            │ state 'Off'                         │
│ ! │ Thermostat.fpp:41:9 │ Thermostat │ state 'Off' has no outgoing         │
│   │                     │            │ transitions (potential deadlock)    │
╰───┴─────────────────────┴────────────┴─────────────────────────────────────╯
✓ Thermostat.fpp
```

`ofpp check --error=deadlock Thermostat.fpp` makes the last one an error,
and exits with 1. `ofpp dot -o thermostat.svg Thermostat.fpp` draws it:

<img src="doc/thermostat.svg" width="600">

A larger example, with nested states and choices, is the satellite
deployment sequence of [doc/DeploySequence.fpp](doc/DeploySequence.fpp):

<img src="doc/deploy.svg" width="600">

## Relation to the upstream tools

The parser is written with Menhir, with no conflicts. The parser and the
checker run on the `fpp-syntax` and `fpp-check` tests of the nasa/fpp
release named in `test/upstream/VERSION`. ofpp agrees with a test when it
reports no error on an input that upstream accepts, and an error at the line
and column that upstream points at on one it rejects. When a test also
compares the `fpp-check -u` report of unconnected ports, ofpp must warn about
the same ports. ofpp agrees with every test of both suites. A test that it
gets wrong goes, with the reason, in the `expected_failures` of
`test/test_fpp.ml` or `test/test_check.ml`.

To move to a new release, run `dune exec -- scripts/sync_upstream.exe
vX` (`--from CLONE` reads a local nasa/fpp clone instead of GitHub), then
`dune test`. Its `expected_failures` test prints each test that ofpp now
gets wrong as an entry to fix or to list with a reason. Commit the result
as "Update the fpp tests to vX".

The warning-level analyses of `ofpp check` have no upstream counterpart,
apart from `unconnected`, which reports the ports that `fpp-check -u`
reports.

The upstream tools draw topologies through `fpp-to-layout`,
`fprime-layout` and fprime-visual, and do not draw state machines. `ofpp
fpv` writes the JSON of fprime-visual without that pipeline. `ofpp to-ml`
has no upstream counterpart, as upstream generates C++.

## `ofpp check`

```
ofpp check [--verbose] [--warning=SPEC] [--error=SPEC] FILE...
```

`ofpp check` parses the files and reports errors and warnings with
`file:line:col` locations. Several files given together are merged into
one translation unit, so references across files resolve. With several
warnings, they are printed as a table. With `--verbose` and one file, the
line of that file also gives its component, state machine and topology
counts. The exit code is 0 when no error is reported and 1 otherwise.

The errors are those of `fpp-check`. They cover redefinitions, undefined
or misused names, dependency cycles, constant expressions and types. They
also cover the rules of components, of instances, and of connection
patterns and port numbering in topologies. In state machines, they cover
initial transitions, duplicate transitions on a signal, reachability,
choice cycles, and the types of signals, actions and guards.

The warnings come from these analyses:

| Analysis | Name | Abbrev. | Warns when |
|---|---|---|---|
| Signal coverage | `coverage` | `cov` | a leaf state handles a declared signal neither itself nor through an ancestor |
| Liveness | `liveness` | `liv` | states form a cycle with no exit (Tarjan's strongly connected components) |
| Unused declarations | `unused` | `unu` | an action, a guard or a signal is never used |
| Transition shadowing | `shadowing` | `sha` | a state handles a signal that an ancestor also handles |
| Deadlock | `deadlock` | `dea` | a leaf state has no outgoing transition, and no ancestor handles a signal for it |
| Unconnected ports | `unconnected` | `unc` | a port with a direction of an instance of a topology has no connection, direct or from a pattern, as `fpp-check -u` reports it |
| Synchronous cycles | `sync_cycle` | `syn` | a cycle of connections goes only to synchronous input ports, which would recurse without bound |

All of them run by default. `--warning` enables or disables them and
`--error` promotes enabled ones to errors; an analysis disabled by
`--warning` cannot be promoted. A spec is a comma-separated list of full
names or abbreviations, each prefixed with `-` to disable or `+` (or
nothing) to enable; `all`, or `A`, names every analysis. A spec that
starts with `-` must be attached to its option: write `--warning=-cov` or
`-w-cov`, since `-w -cov` is read as two options.

```
ofpp check Components/*/*.fpp
ofpp check --warning=-cov model.fpp                 # all but coverage
ofpp check --warning=-all,+deadlock model.fpp       # deadlock only
ofpp check --error=all model.fpp                    # every warning is an error
ofpp check --error=cov,dea --warning=-sha model.fpp
```

## `ofpp dot`

```
ofpp dot [-o FILE] [--sm NAME | --topology NAME] FILE...
```

`ofpp dot` writes [Graphviz](https://graphviz.org) DOT. A state machine
becomes a graph whose nested states are clusters, whose choices are
diamonds, and whose transitions carry their signal, guard and actions. A
topology becomes a graph of its instances and connections, with each
imported topology as a cluster.

Without `-o`, the DOT text goes to stdout. With `-o`, a `.svg`, `.png` or
`.pdf` file is rendered through `dot`, and any other file gets the DOT
text. `--sm` and `--topology` select one state machine or one topology;
`-o` needs one when the files hold several diagrams.

```
ofpp dot model.fpp                    # DOT text to stdout
ofpp dot -o diagram.svg model.fpp     # rendered through dot
ofpp dot --sm Controller model.fpp
ofpp dot --topology UnixDns examples/mirage/mirage.fpp \
  examples/mirage/applications/dns/config.fpp
```

The [gallery](doc/gallery/) holds more state machines next to their
diagrams.

## `ofpp fpv`

```
ofpp fpv [-o FILE] [--topology NAME] FILE...
```

`ofpp fpv` writes topologies as the JSON of fprime-visual, the browser
viewer of F Prime topologies. Instances are laid out in columns by the
longest path that reaches them (Kahn's algorithm), and connections refer to
instances and ports by index. Without `-o`, the JSON goes to stdout.

```
ofpp fpv --topology TcpipStack -o TcpipStack.json examples/mirage/mirage.fpp
```

## `ofpp to-ml`

```
ofpp to-ml [-o FILE] [--sm NAME] [--topologies T1,T2,...] [-t TARGET] FILE...
```

A state machine becomes a module with a type for each leaf state, a state
GADT, a signal variant, the module types `ACTIONS` and `GUARDS`, and a
functor `Make` whose result has `create`, `state` and `step`. The functor
does not compile until every action and guard of the model is implemented.
The module generated for the thermostat has this interface.

```ocaml
module type THERMOSTAT = sig
  type idle
  type heating
  type cooling
  type off

  type _ state =
    | Idle : idle state
    | Heating : heating state
    | Cooling : cooling state
    | Off : off state

  type any = State : _ state -> any
  type signal = TempReading | Shutdown

  module type ACTIONS = sig
    type ctx
    val start_heating : ctx -> unit
    val start_cooling : ctx -> unit
    val stop_hvac : ctx -> unit
  end

  module type GUARDS = sig
    type ctx
    val too_hot : ctx -> bool
    val too_cold : ctx -> bool
  end

  module Make (A : ACTIONS) (G : GUARDS with type ctx = A.ctx) : sig
    type t
    val create : A.ctx -> t
    val state : t -> any
    val step : t -> signal -> t
  end
end
```

Nested states are flattened to their leaves, and a state inherits the
transitions of its ancestors. Each choice is a function that evaluates its
guards.

A topology becomes the OCaml modules of its instances, as functor
applications and module aliases in the order of its connections, and an
entry point for MirageOS. `-t` selects the target of that entry point
(`unix` by default; also `macosx`, `xen`, `qubes`, `hvt`, `spt`, `virtio`,
`muen` and `genode`). The [MirageOS example](examples/mirage/) models the
unikernels of `mirage-skeleton` this way.

Without `-o`, state machine code goes to stdout. With `--topologies`, the
code goes to `main.ml` and its interface to `main.mli` in the current
directory, or to the file of `-o` and the `.mli` next to it.

```
ofpp to-ml Thermostat.fpp                # every state machine to stdout
ofpp to-ml -o thermostat.ml Thermostat.fpp
ofpp to-ml --topologies UnixDns examples/mirage/mirage.fpp \
  examples/mirage/applications/dns/config.fpp
```

## The OCaml library

The `fpp` library parses FPP into an AST and gives the checks and the
generators to OCaml programs; its interface is
[lib/fpp.mli](lib/fpp.mli).

## Development

Building from source needs OCaml 5.4 or later and Dune 3.21 or later. A
checkout also builds the MirageOS examples and the benchmark, whose
dependencies are those of the unreleased `fpp-examples` package.

```
opam install . --deps-only --with-test
dune build
dune runtest
```

`dune runtest` runs the unit tests, among them those over the upstream test
files, and the cram tests of the command line. It also checks the examples
of this README and builds the MirageOS examples. Two sets of tests need more
than OCaml and run on their own.

```
dune build @examples/mirage/run-unikernels   # runs the examples; needs nc
dune build @test/cli/run-graphviz            # ofpp dot -o; needs dot
```

`dune exec -- bench/bench.exe` runs the checks over the upstream test
files, and takes `MEMTRACE=file.ctf` for memtrace.
`scripts/diff-mirage-skeleton.sh` compares the examples with a
`mirage-skeleton` checkout, and `scripts/gen-images.sh` regenerates the
fprime-visual JSON and screenshots under `images/`, with fprime-visual,
Node and Playwright.

## Acknowledgements

FPP is the work of the F Prime team at NASA's Jet Propulsion Laboratory,
who maintain its specification, its reference compiler and its test suite
in [nasa/fpp](https://github.com/nasa/fpp). The test files under
`test/upstream/` come from that repository.

## License

MIT. See [LICENSE](LICENSE).
