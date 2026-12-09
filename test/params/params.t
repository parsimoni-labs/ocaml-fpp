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
