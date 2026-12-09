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
