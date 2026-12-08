# MirageOS Example

This example models the MirageOS module composition layer in FPP.  The FPP
topology graph drives functor application order and `connect` call wiring,
the job that `functoria` does with a combinator DSL, as a typed connection
graph.

## Two-layer design

FPP models MirageOS in two layers, both expressed in the same topology:

### Layer 1: construction (every graph except `Dataflow`)

Construction graphs, such as `connections Connect` and `connections Start`,
drive the OCaml code generator.

- **Functor application.** A connection from an output port to a `connect`
  port gives `module Arp = Arp.Make(Ethernet)`.
- **Assembly order.** A topological sort of the connections orders the
  `connect` calls, through lazy bindings.
- **Connect signatures.** Port types give the parameters of `connect`,
  labelled or positional.

| FPP construct | OCaml codegen |
|---|---|
| `output port eth: serial` | functor argument |
| `ethernet.net -> net.connect` | `module Ethernet = Ethernet.Make(Net)` |
| `instance ipv4(cidr = "...")` | `~cidr:(of_string_exn "...")` |
| `external param device: string` | `Mirage_runtime.register_arg` |

### Layer 2: Dataflow (`connections Dataflow`)

Dataflow connections model runtime callback wiring: which component
sends data to which.  These are validated by the checker (port names
must exist, instances must be declared) but skipped by the OCaml codegen.

| FPP construct | Meaning |
|---|---|
| `output port on_frame: serial` | callback: "I produce frames" |
| `sync input port $input: EthInput` | handler: "I receive frames" |
| `net.on_frame -> ethernet.$input` | net's frame callback calls ethernet's input |

Callbacks are output ports.  The connection graph wires who receives
them.  This is defunctionalisation: the higher-order callback
`listen : (buf -> unit) -> unit` becomes a data message on an output
port, dispatched by the connection graph.

### Both layers in one topology

```fpp
topology TcpipStack {
  instance net
  instance ethernet

  @ Layer 1: construction (functor deps)
  connections Connect {
    ethernet.net -> net.connect
  }

  @ Layer 2: dataflow (runtime callbacks)
  connections Dataflow {
    net.on_frame -> ethernet.$input
    ethernet.on_arp -> arp.recv
    ethernet.on_ipv4 -> ipv4.$input
    ethernet.on_ipv6 -> ipv6.$input
  }
}
```

Construction connections generate OCaml code.  Dataflow connections are
structural documentation that the checker validates. A backend could
generate callback registration code from them.

## File layout

| File | Role |
|---|---|
| `mirage.fpp` | Shared device catalogue: types, ports, components, device instances, sub-topologies |
| `*/config.fpp` | Per-app config: unikernel component, app instances, deployment topology |
| `*/unikernel.ml` | User code: the unikernel implementation |
| `*/unix/main.ml`, `*/unix/main.mli` | Entry point that the `dune` rule generates with `ofpp to-ml --topologies T mirage.fpp config.fpp` |

## Port types

### Connect signatures (Layer 1)

Port definitions encode the `connect` function signature:

```fpp
port SocketConnect(ipv4Only: bool, ipv6Only: bool, _0: Cidr, _1: Cidr6)
port BlockConnect(name: string)
port NetifConnect(_0: string)
```

| FPP param | Generated OCaml | F Prime C++ |
|---|---|---|
| `name: Type` | `~name:value` (labelled) | `name = value` |
| `_N: Type` | positional arg | positional arg |
| struct-typed param | expand fields as labelled args | expand fields |
| struct field with default | optional labelled (omitted if unset) | has default |
| `external param key: T` | Cmdliner runtime term | runtime config |

### Device operations (Layer 2)

Typed ports on interfaces model the module type contract:

```fpp
port BlockRead(offset: U64, _0: Buffer) -> BlockError
port NetWrite($size: U32, _0: Buffer) -> NetError
port IpInput(src: IpAddr, dst: IpAddr, _0: Buffer)
```

These generate `module type` declarations (`.mli`: real sig path,
`.ml`: expanded from FPP ports for compiler checking).

### Callbacks as output ports

A callback like `Mirage_net.listen : t -> (buf -> unit Lwt.t) -> unit Lwt.t`
is two things: a registration point and a reverse data flow.  In FPP:

```fpp
passive component Netif {
  import Mirage_net.S
  sync input port connect: NetifConnect   @ Layer 1: how to construct
  output port on_frame: serial            @ Layer 2: callback direction
}
```

The component declares what data it produces (output port).  The
topology wires who receives it (connection).  No higher-order type is
needed: the graph is a defunctionalised representation of the
callback program.

## Instance param overrides

Per-topology build-time values use an ofpp extension of the instance
specifier syntax, which fpp-check rejects:

```fpp
topology TcpipStack {
  instance ipv4(cidr = "10.0.0.2/24")
  instance ip(ipv4Only = false, ipv6Only = false)
}

topology SocketStack {
  instance udpv4v6_socket(ipv4Only = false, ipv6Only = false, _0 = "0.0.0.0/0", _1 = None)
}
```

Values are FPP expressions (bool, int, string, identifier), making them
target-independent.  Unresolved required params cause OCaml compile
errors; unresolved optional params (struct fields with defaults) are
silently omitted.

## Annotation correspondence

| FPP annotation | Effect | Example |
|---|---|---|
| `@ ocaml.type T` on a top-level abstract type, enum or struct | The FPP type is the OCaml type `T` | `@ ocaml.type Ipaddr.V4.Prefix.t` on `type Cidr` |
| `@ ocaml.type T` on a `sync input port` | The port is a value of type `T` in the module type | |
| `@ ocaml.name n` on such a port | The value is called `n` | |
| `@ ocaml.sig P` on an `import` | The module type is `P` | `@ ocaml.sig Cohttp_lwt.S.Client` on `import Cohttp_mirage.Client.S` |
| `@ ocaml.optional` on a `param`, or on an output port of a `Runtime` component | An optional argument, left out when unset | |
| `@ ocaml.positional` on a `param` | A positional argument | |

Other module names and signatures come from the FPP structure:

- An instance name gives the OCaml module name, capitalised: `instance ethernet` gives `Ethernet`.
- A component path gives the functor path: `instance ipv4: Static_ipv4.Make` gives `Static_ipv4.Make(...)`.
- `import Mirage_block.S` gives `module type Ramdisk = Mirage_block.S`.
- An unqualified component gives `Instance_name.Make`.

## Topology composition

Sub-topologies are shared via `import`:

```fpp
topology SocketStack {
  instance udpv4v6_socket(...)
  instance tcpv4v6_socket(...)
  instance stackv4v6
  connections Connect {
    stackv4v6.udp -> udpv4v6_socket.connect
    stackv4v6.tcp -> tcpv4v6_socket.connect
  }
}

topology UnixNetwork {
  import SocketStack
  instance stackv4v6
  instance unikernel
  connections Start {
    unikernel.stack -> stackv4v6.connect
  }
}
```

## Configuration and runtime parameters

The example uses three mechanisms for configuration:

1. **Instance param overrides.** `instance name(param = value)`, an ofpp
   extension, gives a build-time value that does not depend on the target.
2. **Init specs.** `phase N "code"` gives a target-specific code string.
3. **`external param`.** A value set at run time, through a Cmdliner term.

### F Prime param protocol

F Prime gives a component with parameters a `param get port` and a
`param set port`.  The OCaml backend reads `external param` values from
Cmdliner arguments and does not use those ports.  A C++ backend would use
the F Prime parameter database.

```fpp
passive component Ccm_block {
  import Mirage_block.S
  external param key: string
  param get port prmGetOut
  param set port prmSetOut
  output port block: serial
}
```

## Entry points

Topologies passed to `ofpp to-ml --topologies` generate a
`Mirage_runtime`-based entry point.

The generated code uses **applicative** functor semantics for type
sharing, and **lazy bindings** for runtime initialisation (generative
at the value level).

## Generating code

```sh
# Single topology
ofpp to-ml --topologies UnixNetwork mirage.fpp device-usage/network/config.fpp

# Multiple topologies
ofpp to-ml --topologies UnixNetwork,UnixDns mirage.fpp \
  device-usage/network/config.fpp applications/dns/config.fpp
```

## Key design differences from Mirage/Functoria

| Aspect | Mirage | ofpp |
|---|---|---|
| Input format | OCaml combinator DSL (`config.ml`) | FPP: `mirage.fpp` + `config.fpp` |
| Module naming | Generated with a counter (`Tcpip_stack_socket_v4v6__13`) | The instance name (`Socket_stack`) |
| Async style | `Lwt.Infix` (`>>=`) | `Lwt.Syntax` (`let*`) |
| Runtime args | `Mirage_runtime.register_arg` | `external param` |
| Connect params | Hardcoded in combinator | Port types + instance overrides |
| Callbacks | Not modeled | Output ports + `Dataflow` connections |

## Adapters

The `adapters/` directory contains thin wrappers that bridge MirageOS
libraries to the FPP codegen conventions.  Each adapter makes an
upstream module look like a standard FPP device (functor with
`connect`/`start`).

| Adapter | Wraps | Why |
|---|---|---|
| `conduit_tcp.ml` | `Conduit_mirage.TCP(S)` | Adds `start`, the identity since the stack value is the conduit value, so the code generator can wire it as a normal device |
| `conduit_tls.ml` | `Conduit_mirage.TLS(Conduit_mirage.TCP(S))` | Like `conduit_tcp` but adds TLS support so the server can accept both TCP and TLS listeners |
| `stackv4v6.ml` | `Tcpip_stack_socket.V4V6` | Provides a functor shell: the upstream module is not a functor but the code generator expects one |
| `dns_resolver.ml` | `Dns_client_mirage.Make(S)(H)` | Unpacks the `(S.t * H.t)` tuple that `connect` expects into separate arguments for the connection graph |
| `resolver_unix.ml` | `Resolver_mirage.Make(S)` | Adds `connect` that calls `v` and unwraps the result so the codegen can use it as a device constructor |
| `backend.ml` | `Basic_backend.Make` | Wraps the synchronous `create` as `connect` returning `Lwt.t` for the in-memory Vnetif backend |

Adapters are local to the examples and are not part of the `fpp`
library.  Application-specific adapters (like `git_store.ml` and
`git_ctx.ml` in the git example) live alongside the unikernel code.

## Known limitations

- **Option types.** FPP lacks option types, so optional positional args
  must use identifier values like `None` in instance overrides.
- **`connect` signature assumption.** The code generator calls the
  first `sync input port` or `async input port` of a component as its
  constructor.  A library whose constructor is not `connect` (for
  example `connect_device` or `start`) names that port after it.
- **Dataflow codegen.** `connections Dataflow` is structural
  documentation validated by the checker.  The OCaml backend does not
  generate callback registration code from dataflow connections.
