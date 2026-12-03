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
 (synopsis "Static analysis and test generation for NASA F Prime FPP models")
 (description
  "FPP parser, static analysis (state machine reachability, deadlock detection, topology checks), and test generation for NASA F Prime models.")
 (depends
  (ocaml
   (>= 5.4))
  (dune
   (>= 3.20))
  fmt
  jsont
  menhir
  menhirLib
  (cmdliner (>= 2.1.0))
  console
  conf-graphviz
  (alcotest :with-test)
  (mdx :with-test)
  (memtrace :with-test)
  (logs :with-test)
  (lwt :with-test)
  (base-unix :with-test)
  (h1 :with-test)
  (tls :with-test)
  (optint :with-test)
  (mirage-net :with-test)
  (mirage-crypto :with-test)
  (fpath :with-test)
  (domain-name :with-test)
  (h2
   (and
    :with-test
    (>= 0.13.0)))
  (bigstringaf :with-test)
  (cstruct :with-test)
  (macaddr :with-test)
  (mirage-block :with-test)
  (mirage-vnetif :with-test)
  (ethernet :with-test)
  (arp :with-test)
  (conduit-mirage :with-test)
  (cohttp-mirage :with-test)
  (tar-mirage :with-test)
  (tcpip :with-test)
  (mirage-kv :with-test)
  (mirage-kv-mem :with-test)
  (happy-eyeballs-mirage :with-test)
  (dns-client-mirage :with-test)
  (mirage-runtime
   (and
    :with-test
    (>= 4.10.0)))
  (mirage-bootvar
   (and
    :with-test
    (>= 1.0.1)))
  (cmdliner-stdlib :with-test)
  (mirage-logs :with-test)
  (mirage-unix
   (and
    :with-test
    (>= 5.0.0)))
  (mirage-crypto-rng-mirage (and (>= 2.0.0) :with-test))
  (mirage-crypto-rng (and (>= 2.0.0) :with-test))
  (duration :with-test)
  (mirage-sleep :with-test)
  (mirage-mtime :with-test)
  (mirage-ptime :with-test)
  (mirage-block-ramdisk :with-test)
  (mirage-net-unix :with-test)
  (mirage-solo5 :with-test)
  (mirage-net-solo5 :with-test)
  (uri :with-test)
  (ipaddr :with-test)
  (charrua (and (>= 3.0.0) :with-test))
  (charrua-server (and (>= 3.0.0) :with-test))
  (crunch :with-test)
  (dune-build-info :with-test)
  (chamelon :with-test)
  (hxd :with-test)
  (mirage-block-unix :with-test)
  (mirage-flow :with-test)
  (git :with-test)
  (git-unix :with-test)
  (tls-mirage :with-test)
  (paf :with-test)
  (happy-eyeballs-lwt :with-test)
  (digestif :with-test)
  (ptime :with-test)
  (mimic (and (>= 0.0.9) :with-test))
  (mimic-happy-eyeballs (and (>= 0.0.9) :with-test))
  (ca-certs-nss :with-test)
  (x509 :with-test)
  (mirage-crypto-pk :with-test)
  (magic-mime :with-test)
  (randomconv :with-test)
  (cohttp :with-test)
  (cohttp-lwt :with-test)
  (base64 :with-test)
  (checkseum
   (and
    :with-test
    (>= 0.4.0)))
  (httpaf :with-test)
  (ohex :with-test)
  (rresult :with-test)
  (sexplib0 :with-test)
  (chamelon-unix :with-test)
  (odoc :with-doc)))
