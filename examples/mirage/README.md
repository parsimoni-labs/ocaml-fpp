# MirageOS examples

These examples model in FPP how MirageOS composes the modules of a
unikernel. The topology of a unikernel gives the order of its functor
applications and the arguments of its `connect` calls. `functoria` does the
same with a combinator DSL; here it is a typed connection graph.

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
  labeled or positional.

| FPP construct | OCaml codegen |
|---|---|
| `output port eth: serial` | functor argument |
| `ethernet.net -> net.connect` | `module Ethernet = Ethernet.Make(Net)` |
| `instance ipv4(cidr = "...")` | `~cidr:(of_string_exn "...")` |
| `external param device: string` | `Mirage_runtime.register_arg` |

### Layer 2: Dataflow (`connections Dataflow`)

Dataflow connections model which component sends data to which through
callbacks at run time. The checker checks them like any connection (the
ports and the instances must exist), and the OCaml code generator skips
them.

| FPP construct | Meaning |
|---|---|
| `output port on_frame: serial` | callback: "I produce frames" |
| `sync input port $input: EthInput` | handler: "I receive frames" |
| `net.on_frame -> ethernet.$input` | net's frame callback calls ethernet's input |

A callback is an output port, and the connection graph says who receives
it. The higher-order callback `listen : (buf -> unit) -> unit` becomes a
message on an output port that the connection graph dispatches, which is a
defunctionalization of the callback.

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

Construction connections generate OCaml code. Dataflow connections are
checked, and generate nothing.

## File layout

| File | Role |
|---|---|
| `mirage.fpp` | The types, ports, components, device instances and sub-topologies that the examples share |
| `*/config.fpp` | The unikernel component of one example, its instances and the topology it deploys |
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
| `name: Type` | `~name:value` (labeled) | `name = value` |
| `_N: Type` | positional arg | positional arg |
| struct-typed param | expand fields as labeled args | expand fields |
| struct field with default | optional labeled (omitted if unset) | has default |
| `external param key: T` | Cmdliner runtime term | runtime config |

### Device operations (Layer 2)

Typed ports on interfaces model the module type contract:

```fpp
port BlockRead(offset: U64, _0: Buffer) -> BlockError
port NetWrite($size: U32, _0: Buffer) -> NetError
port IpInput(src: IpAddr, dst: IpAddr, _0: Buffer)
```

They generate `module type` declarations. The `.mli` names the module type
of the library, and the `.ml` spells it out from the FPP ports so that the
compiler checks one against the other.

### Callbacks as output ports

A callback like `Mirage_net.listen : t -> (buf -> unit Lwt.t) -> unit Lwt.t`
is two things: a registration point and a reverse data flow. In FPP:

```fpp
passive component Netif {
  import Mirage_net.S
  sync input port connect: NetifConnect   @ Layer 1: how to construct
  output port on_frame: serial            @ Layer 2: callback direction
}
```

The component declares the data that it produces as an output port, and
the topology connects it to the component that receives it. No
higher-order type is needed.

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

Values are FPP expressions (Booleans, integers, strings or identifiers), so
they do not depend on the target. A required parameter with no value is an
OCaml compilation error. An optional one, a struct field with a default, is
left out.

## Annotation correspondence

| FPP annotation | Effect | Example |
|---|---|---|
| `@ ocaml.type T` on an abstract type, enum or struct, in a module or not | The FPP type is the OCaml type `T` wherever it is used | `@ ocaml.type Ipaddr.V4.Prefix.t` on `type Cidr` |
| `@ ocaml.type T` on a `sync input port` | The port is a value of type `T` in the module type | |
| `@ ocaml.name n` on such a port | The value is called `n` | |
| `@ ocaml.sig P` on an `import` | The module type is `P` | `@ ocaml.sig Cohttp_lwt.S.Client` on `import Cohttp_mirage.Client.S` |
| `@ ocaml.optional` on a `param`, or on an output port of a `Runtime` component | An optional argument, left out when unset | |
| `@ ocaml.positional` on a `param` | A positional argument | |

Other module names and signatures come from the FPP structure:

- An instance name gives the OCaml module name, capitalized: `instance ethernet` gives `Ethernet`, and so does `M.ethernet`. Where another instance of the topologies generated together has a name spelt the same, an instance gets its full name, with `_` for each dot: `M.ethernet` and `N.ethernet` give `M_ethernet` and `N_ethernet`. Two instances whose names are still spelt the same are an error.
- The full name of a component gives the functor path: `instance ipv4: Static_ipv4.Make` gives `Static_ipv4.Make(...)`.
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

A `param` that no override or init spec sets is a command-line option of
the unikernel, named after the parameter in kebab case: `param tlsPort`
gives `--tls-port`. When several instances of the topologies generated
together have a parameter of that name, the option of each starts with the
name of its instance, as a Mirage key starts with its group: `--left-gain`
and `--right-gain`. An instance that several of these topologies share has
one option.

### F Prime param protocol

F Prime gives a component with parameters a `param get port` and a
`param set port`. The OCaml backend reads `external param` values from
Cmdliner arguments and does not use those ports. A C++ backend would use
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
sharing, and **lazy bindings** for runtime initialization (generative
at the value level).

## Generating code

```sh
# Single topology
ofpp to-ml --topologies UnixNetwork mirage.fpp device-usage/network/config.fpp

# Multiple topologies
ofpp to-ml --topologies UnixNetwork,UnixDns mirage.fpp \
  device-usage/network/config.fpp applications/dns/config.fpp
```

## Differences from Mirage and Functoria

| Aspect | Mirage | ofpp |
|---|---|---|
| Input format | OCaml combinator DSL (`config.ml`) | FPP: `mirage.fpp` + `config.fpp` |
| Module naming | Generated with a counter (`Tcpip_stack_socket_v4v6__13`) | The instance name (`Socket_stack`) |
| Async style | `Lwt.Infix` (`>>=`) | `Lwt.Syntax` (`let*`) |
| Runtime args | `Mirage_runtime.register_arg` | `external param` |
| Connect params | Hardcoded in combinator | Port types + instance overrides |
| Callbacks | Not modeled | Output ports + `Dataflow` connections |

## Adapters

The modules of `adapters/` give MirageOS libraries the shape that the code
generator expects of a device, a functor with `connect` or `start`.

| Adapter | Wraps | Why |
|---|---|---|
| `conduit_tcp.ml` | `Conduit_mirage.TCP(S)` | Adds `start`, the identity since the stack value is the conduit value, so the code generator can wire it as a normal device |
| `conduit_tls.ml` | `Conduit_mirage.TLS(Conduit_mirage.TCP(S))` | Like `conduit_tcp` but adds TLS support so the server can accept both TCP and TLS listeners |
| `stackv4v6.ml` | `Tcpip_stack_socket.V4V6` | Provides a functor shell: the upstream module is not a functor but the code generator expects one |
| `dns_resolver.ml` | `Dns_client_mirage.Make(S)(H)` | Unpacks the `(S.t * H.t)` tuple that `connect` expects into separate arguments for the connection graph |
| `resolver_unix.ml` | `Resolver_mirage.Make(S)` | Adds `connect` that calls `v` and unwraps the result so the codegen can use it as a device constructor |
| `backend.ml` | `Basic_backend.Make` | Wraps the synchronous `create` as `connect` returning `Lwt.t` for the in-memory Vnetif backend |

Adapters belong to the examples, not to the `fpp` library. The adapters of
one application, such as `git_store.ml` and `git_ctx.ml` of the git
example, sit next to its unikernel.

## Known limitations

- **Option types.** FPP lacks option types, so optional positional args
  must use identifier values like `None` in instance overrides.
- **`connect` signature assumption.** The code generator calls the
  first `sync input port` or `async input port` of a component as its
  constructor. A library whose constructor is not `connect` (for
  example `connect_device` or `start`) names that port after it.
- **Dataflow code generation.** The OCaml backend generates no callback
  registration from `connections Dataflow`.
