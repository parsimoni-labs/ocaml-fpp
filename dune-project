(lang dune 3.21)

(using menhir 2.1)

(using mdx 0.4)

(name fpp)

(implicit_transitive_deps false)

(generate_opam_files true)

(license MIT)

(authors "Thomas Gazagnaire")

(maintainers "Thomas Gazagnaire")

(source
 (github parsimoni-labs/ocaml-fpp))

(package
 (name fpp)
 (synopsis "Parser, checker and OCaml code generator for NASA F Prime FPP models")
 (description
  "ofpp parses FPP, the modelling language of NASA's F Prime flight software framework. It checks models with the errors of the upstream fpp-check and warning-level analyses of its own, renders state machines and topologies as Graphviz DOT and fprime-visual JSON, and generates OCaml from them. The fpp library gives the parser and the checks to OCaml programs.")
 (depends
  (ocaml
   (>= 5.4))
  fmt
  jsont
  (menhir (and :build (>= 20180523)))
  menhirLib
  (cmdliner (>= 2.1.0))
  console
  (alcotest :with-test)
  (mdx :with-test)
  (odoc :with-doc)))

(package
 (name fpp-examples)
 (synopsis "The MirageOS examples and the benchmark of ofpp, not released")
 (description
  "The dependencies of the MirageOS examples under examples/mirage and of the benchmark under bench, which dune build and dune runtest build in a checkout: opam install . --deps-only --with-test installs them with the test dependencies of fpp.")
 (allow_empty)
 (depends
  (ocaml
   (>= 5.4))
  memtrace
  logs
  lwt
  base-unix
  h1
  tls
  optint
  mirage-net
  mirage-crypto
  fpath
  domain-name
  (h2
   (>= 0.13.0))
  bigstringaf
  cstruct
  macaddr
  mirage-block
  mirage-vnetif
  ethernet
  arp
  conduit-mirage
  cohttp-mirage
  tar-mirage
  tcpip
  mirage-kv
  mirage-kv-mem
  happy-eyeballs-mirage
  dns-client-mirage
  (mirage-runtime
   (>= 4.10.0))
  (mirage-bootvar
   (>= 1.0.1))
  cmdliner-stdlib
  mirage-logs
  (mirage-unix
   (>= 5.0.0))
  (mirage-crypto-rng-mirage (>= 2.0.0))
  (mirage-crypto-rng (>= 2.0.0))
  duration
  mirage-sleep
  mirage-mtime
  mirage-ptime
  mirage-block-ramdisk
  mirage-net-unix
  mirage-solo5
  mirage-net-solo5
  uri
  ipaddr
  (charrua (>= 3.0.0))
  (charrua-server (>= 3.0.0))
  crunch
  dune-build-info
  chamelon
  hxd
  mirage-block-unix
  mirage-flow
  git
  git-unix
  tls-mirage
  paf
  happy-eyeballs-lwt
  digestif
  ptime
  (mimic (>= 0.0.9))
  (mimic-happy-eyeballs (>= 0.0.9))
  ca-certs-nss
  x509
  mirage-crypto-pk
  magic-mime
  randomconv
  cohttp
  cohttp-lwt
  base64
  (checkseum
   (>= 0.4.0))
  httpaf
  ohex
  rresult
  sexplib0
  chamelon-unix
  (ocamlfind (and :with-test (>= 1.9.8)))))
