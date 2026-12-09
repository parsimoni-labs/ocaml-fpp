The Cmdliner terms that ofpp to-ml generates for parameters compile with
mirage-runtime and take their values from the command line.

  $ compile() { ocamlfind ocamlopt -package cmdliner,mirage-runtime -linkpkg "$@" -o params.exe 2>&1; }

Parameters with no default are required options
  $ cat > params.fpp <<EOF
  > passive component Mixer {
  >   param gain: F64
  >   param level: U32
  >   param label: string
  >   param big: I64
  >   param enabled: bool
  > }
  > instance mixer: Mixer base id 0x100
  > topology T {
  >   instance mixer
  > }
  > EOF
  $ ofpp to-ml params.fpp > params.ml
  $ cat > mixer.ml <<'IMPL'
  > let connect ~gain ~level ~label ~big ~enabled =
  >   Printf.printf "gain %g, level %d, label %s, big %Ld, enabled %b\n" gain
  >     level label big enabled
  > IMPL
  $ cat > main.ml <<'IMPL'
  > let () =
  >   Mirage_runtime.with_argv
  >     (Mirage_runtime.runtime_args ())
  >     "params"
  >     [| "params"; "--gain=2.5"; "--level=3"; "--label=x"; "--big=4" |];
  >   Lazy.force Params.connect
  > IMPL
  $ compile mixer.ml params.ml main.ml && ./params.exe
  gain 2.5, level 3, label x, big 4, enabled false

Defaults that are not literals take the values of their constant expressions
  $ cat > params.fpp <<EOF
  > constant G = 2.0
  > passive component Tuner {
  >   param offset: F64 default -1.0
  >   param steps: U32 default 1 + 2
  >   param ratio: F64 default G
  >   param wide: I64 default -0x10
  > }
  > instance tuner: Tuner base id 0x200
  > topology U {
  >   instance tuner
  > }
  > EOF
  $ ofpp to-ml params.fpp > params.ml
  $ cat > tuner.ml <<'IMPL'
  > let connect ~offset ~steps ~ratio ~wide =
  >   Printf.printf "offset %g, steps %d, ratio %g, wide %Ld\n" offset steps
  >     ratio wide
  > IMPL
  $ cat > main.ml <<'IMPL'
  > let () =
  >   Mirage_runtime.with_argv
  >     (Mirage_runtime.runtime_args ())
  >     "params" [| "params" |];
  >   Lazy.force Params.connect
  > IMPL
  $ compile tuner.ml params.ml main.ml && ./params.exe
  offset -1, steps 3, ratio 2, wide -16

A base id and the overrides of an instance are constant expressions, which
the generated code takes the values of
  $ cat > params.fpp <<EOF
  > constant Level = 3
  > passive component Mixer {
  >   param gain: F64 default 1.0
  >   param level: U32
  >   param offset: I32
  > }
  > instance mixer: Mixer base id 0x100 + 1
  > topology V {
  >   instance mixer(level = Level, offset = -(Level + 1))
  > }
  > EOF
  $ ofpp to-ml params.fpp > params.ml
  $ cat > mixer.ml <<'IMPL'
  > let connect ~gain ~level ~offset =
  >   Printf.printf "gain %g, level %d, offset %d\n" gain level offset
  > IMPL
  $ cat > main.ml <<'IMPL'
  > let () =
  >   Mirage_runtime.with_argv
  >     (Mirage_runtime.runtime_args ())
  >     "params" [| "params" |];
  >   Lazy.force Params.connect
  > IMPL
  $ compile mixer.ml params.ml main.ml && ./params.exe
  gain 1, level 3, offset -4

An override that OCaml cannot write in the type of its parameter is an error
  $ cat > params.fpp <<EOF
  > passive component Mixer {
  >   param level: U32
  > }
  > instance mixer: Mixer base id 0x100
  > topology W {
  >   instance mixer(level = "high")
  > }
  > EOF
  $ ofpp to-ml params.fpp
  ✗ params.fpp:6:26: error: OCaml cannot write the value "high" in the type U32
  [1]

A parameter is bound to its own name, or to the names of its instance and its
own where another parameter of the topology has a name that is spelt the same
in OCaml. Two parameters bound to the same name, or one bound to the name of an
instance, are errors
  $ cat > params.fpp <<EOF
  > passive component Mixer {
  >   param c: U32
  >   param bC: U32
  > }
  > passive component Tuner {
  >   param gain: F64
  > }
  > instance a_b: Mixer base id 0x100
  > instance a: Mixer base id 0x200
  > instance gain: Tuner base id 0x300
  > topology X {
  >   instance a_b
  >   instance a
  >   instance gain
  > }
  > EOF
  $ ofpp to-ml params.fpp
  ✗ params.fpp:3:9: error: parameter 'a_b.c' and parameter 'a.bC' have the same OCaml name a_b_c
  ✗ params.fpp:6:9: error: parameter 'gain.gain' has the OCaml name gain, which the generated module defines
  [1]

Instances that have a parameter of the same name have a flag each: the
name of the instance, a dash and the name of the parameter
  $ cat > params.fpp <<EOF
  > passive component Mixer {
  >   param gain: F64 default 1.0
  > }
  > instance left: Mixer base id 0x100
  > instance right: Mixer base id 0x200
  > topology X {
  >   instance left
  >   instance right
  > }
  > EOF
  $ ofpp to-ml params.fpp > params.ml
  $ cat > left.ml <<'IMPL'
  > let connect ~gain = Printf.printf "left %g\n" gain; Lwt.return ()
  > IMPL
  $ cat > right.ml <<'IMPL'
  > let connect ~gain = Printf.printf "right %g\n" gain; Lwt.return ()
  > IMPL
  $ cat > main.ml <<'IMPL'
  > let () =
  >   Mirage_runtime.with_argv
  >     (Mirage_runtime.runtime_args ())
  >     "params"
  >     [| "params"; "--left-gain=2"; "--right-gain=3" |];
  >   Lwt_main.run (Lazy.force Params.connect)
  > IMPL
  $ ocamlfind ocamlopt -package cmdliner,mirage-runtime,lwt.unix -linkpkg left.ml right.ml params.ml main.ml -o params.exe 2>&1 && ./params.exe
  left 2
  right 3

The topologies generated together register the flag of a parameter once,
and name it across them: an instance that two topologies share has one flag
  $ cat > params.fpp <<EOF
  > passive component Mixer {
  >   param gain: F64 default 1.0
  > }
  > passive component Tuner {
  >   param gain: F64 default 1.0
  > }
  > instance mixer: Mixer base id 0x100
  > instance tuner: Tuner base id 0x200
  > topology A {
  >   instance mixer
  > }
  > topology B {
  >   instance mixer
  >   instance tuner
  > }
  > EOF
  $ ofpp to-ml --topologies A,B -o both.ml params.fpp
  $ grep -o 'Arg.info ~doc:"[a-z]*" \[[^]]*\]' both.ml
  Arg.info ~doc:"gain" ["mixer-gain"]
  Arg.info ~doc:"gain" ["tuner-gain"]
  $ ofpp to-ml params.fpp > params.ml
  $ cat > mixer.ml <<'IMPL'
  > let connect ~gain = Printf.printf "mixer %g\n" gain; Lwt.return ()
  > IMPL
  $ cat > tuner.ml <<'IMPL'
  > let connect ~gain = Printf.printf "tuner %g\n" gain; Lwt.return ()
  > IMPL
  $ cat > main.ml <<'IMPL'
  > let () =
  >   Mirage_runtime.with_argv
  >     (Mirage_runtime.runtime_args ())
  >     "params"
  >     [| "params"; "--mixer-gain=2"; "--tuner-gain=3" |];
  >   Lwt_main.run (Lazy.force Params.A.connect);
  >   Lwt_main.run (Lazy.force Params.B.connect)
  > IMPL
  $ ocamlfind ocamlopt -package cmdliner,mirage-runtime,lwt.unix -linkpkg mixer.ml tuner.ml params.ml main.ml -o params.exe 2>&1 && ./params.exe
  mixer 2
  mixer 2
  tuner 3
