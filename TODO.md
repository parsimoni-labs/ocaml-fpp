# TODO - ofpp (OCaml FPP)

## Static analysis (`ofpp check`)

### State machines

Each check below cites the standard, tool or incident that motivates it.

#### Determinism

- [ ] **Guard mutual exclusivity.** When a state has several guarded
      transitions on the same signal, warn if the guards are not provably
      exclusive, as they make the machine nondeterministic. SCADE proves
      determinism and completeness
      ([SCADE semantics](https://www.di.ens.fr/~pouzet/bib/tase17.pdf)), and
      Intel's
      [Safe State Machine](https://www.intel.com/content/www/us/en/docs/programmable/683283/18-1/safe-state-machine.html)
      guidelines require it.

#### Types and ranges

- [ ] **Numeric range checking.** A literal value fits its declared type
      (`-1` is not a `U8`, nor is `300`)
      ([nasa/fpp#102](https://github.com/nasa/fpp/issues/102)). FpySequencer
      unit tests have hit arithmetic overflows
      ([fprime#4397](https://github.com/nasa/fprime/issues/4397),
      [fprime#4325](https://github.com/nasa/fprime/issues/4325)).
- [ ] **Infinity exclusion.** Reject non-finite floating-point constants
      (`constant a = 1e10000`), including an F64 value that overflows to
      infinity as an F32
      ([nasa/fpp#345](https://github.com/nasa/fpp/issues/345)).
- [ ] **Buffer size validation.** The serialized size of a typed signal fits
      in `FW_SM_SIGNAL_BUFFER_MAX_SIZE` (128 bytes by default, in
      `FpConstants.fpp`). An overflow at run time is an assertion failure
      ([nasa/fpp#679](https://github.com/nasa/fpp/issues/679),
      [fprime#1626](https://github.com/nasa/fprime/issues/1626)).

#### Coverage (DO-178C)

- [ ] **Dead transition detection.** Warn about a transition whose guard can
      never hold given the structure of the machine, as Stateflow's dead
      logic detection does
      ([MathWorks](https://www.mathworks.com/help/stateflow/ug/stateflow-edit-time-checks.html)).
      It supports the structural coverage of DO-178C section 6.4.4.2
      ([LDRA](https://ldra.com/do-178c/)).
- [ ] **Bounded response.** Each signal is handled within a bounded number
      of transitions, so that a command such as an abort is never deferred
      without bound. Related to rule 2 of JPL's "Power of 10"
      ([Holzmann](https://spinroot.com/gerard/pdf/P10.pdf)).

#### Interfaces

- [ ] **Signal-port mapping.** When a state machine is embedded in a
      component, each of its signals has a port or an event as its source.
      Boeing's Starliner OFT-1 (2019) had a valve mapping error
      ([SpaceNews](https://spacenews.com/starliner-investigation-finds-numerous-problems-in-boeing-software-development-process/)).
      This needs an analysis across components.
- [ ] **Queue capacity analysis.** Estimate whether queue sizes suffice for
      the signal patterns. FpySequencer has crashed on a full queue during
      long sequences
      ([fprime#4359](https://github.com/nasa/fprime/issues/4359),
      [fprime#4155](https://github.com/nasa/fprime/issues/4155)).
- [ ] **State telemetry.** Warn when no telemetry channel reports the
      `State` enum of a state machine instance.

### Topologies

- [ ] **Port numbering gaps.** Warn when the connected indices of a port
      array are not contiguous (`0` and `2` but not `1`), which suggests a
      missing connection.
- [ ] **Pattern completeness.** When a connection pattern is used, every
      eligible instance takes part in it.

## Test generation (`ofpp test`)

Three output formats, all derived from the model.

### `--format=gtest` (default, standalone C++)

Generate GTest test cases with the F Prime test macros:

- [ ] **State machine coverage**: all states, transitions and guards.
- [ ] **Command coverage**: all opcodes and parameter combinations.
- [ ] **Event coverage**: all events at all severity levels.
- [ ] **Telemetry coverage**: all channels and update modes.
- [ ] **Port coverage**: every invocation of sync, async and guarded ports.
- [ ] **Boundary tests**: type bounds (U8: 0 and 255, I16: -32768 and
      32767).
- [ ] **Component kind tests**: passive (sync, guarded), active (queue,
      dispatch, priority) and queued (bounds, poke).

### `--format=vectors` (portable JSON)

- [ ] Test cases as JSON that any test runner can read.

### `--format=ocaml` (property-based, needs fprime-ocaml)

- [ ] QCheck generators for FPP types.
- [ ] QCheck-STM conformance tests for state machines.
- [ ] Crowbar fuzzing guided by AFL.

## Code generation (`ofpp to-ml`)

- [ ] Generate OCaml types from the type definitions of modules and
      components (structs, enums, arrays), as it does for those of state
      machines.
- [ ] Generate test harness stubs.

### Tuple-packed `connect` arguments

Some MirageOS functors take their dependencies as one tuple in `connect`:
`Dns_client_mirage.Make(S)(H).connect` takes `(S.t * H.t)`. The generated
code passes curried arguments, so `examples/mirage/adapters/dns_resolver.ml`
unpacks the tuple.

- [ ] **Detect tuple-packed `connect` signatures.** When the `connect` of a
      component takes several dependencies as a tuple, generate `(a, b)`
      instead of `a b`.
- [ ] **Delete `adapters/dns_resolver.ml`**, and use
      `Dns_client_mirage.Make` directly.

## Infrastructure

- [ ] Run CI on macOS as well as Ubuntu.
- [ ] Publish to opam.
- [ ] Publish the API documentation.

## Upstream language proposals

Proposals on the `nasa/fpp` tracker that would allow new checks once the
specification and the syntax have them.

- [ ] **Scoped signals, actions and guards**
      ([nasa/fpp#592](https://github.com/nasa/fpp/issues/592)). Signals,
      actions and guards defined inside a state are visible only to that
      state and its substates; today every declaration is visible in the
      whole machine. A check could then report a signal raised from the wrong
      scope, and the unused-declaration analysis could be tighter. Yakindu validates triggers per region in the same way.
- [ ] **If-else in state transition specifiers**
      ([nasa/fpp#911](https://github.com/nasa/fpp/issues/911)). A guard and
      an else on a transition, without a choice. Related to local transitions
      ([statecharts.dev](https://statecharts.dev/glossary/local-transition.html)).
      New checks: a redundant guard (if and else cover every case) and local
      transitions with needless exit or entry actions.
- [ ] **Default actions on signals**
      ([nasa/fpp#628](https://github.com/nasa/fpp/issues/628)). A fallback
      action for a signal at the level of the machine, for every state that
      does not handle it; today this needs a wrapping parent state. Shadowing
      would then distinguish a default from an explicit handler, and a
      default would satisfy coverage.
- [ ] **Emit events on state machine signals**
      ([nasa/fpp#593](https://github.com/nasa/fpp/issues/593)). Attach
      component events to signal handlers directly, instead of through
      actions. New checks: the types of signals and events agree, as do the
      number of event arguments and the severities.

## Research

- [ ] **NuSMV or nuXmv export**, to check safety and liveness properties in
      CTL or LTL. DO-333, the formal methods supplement to DO-178C, gives
      certification credit for model checking
      ([NASA DO-333 case studies](https://ntrs.nasa.gov/citations/20140004055),
      [MDPI formal analysis](https://www.mdpi.com/2079-9292/9/2/327)).
- [ ] **State invariants.** Let a model declare properties that hold in a
      state (`AG(in_ARMED -> sensors_valid)`), checked statically or turned
      into tests.
- [ ] **Mutation testing**: mutate the model and check that the tests catch
      it.
- [ ] **Symbolic execution through guards**, with a constraint solver, to
      find dead guards and prove guards exclusive.
- [ ] **Assume-guarantee contracts** for topologies, as in AGREE.
- [ ] **WCET propagation and timing analysis.**
