Parse a valid FPP file
  $ cat > hello.fpp <<EOF
  > constant x = 42
  > EOF
  $ ofpp check hello.fpp
  ✓ hello.fpp

Parse a valid FPP file with verbose output
  $ ofpp check -v hello.fpp
  ✓ hello.fpp (0 components, 0 state machines, 0 topologies)

Parse multiple files
  $ cat > a.fpp <<EOF
  > enum Color { Red, Green, Blue }
  > EOF
  $ cat > b.fpp <<EOF
  > struct Point { x: F64, y: F64 }
  > EOF
  $ ofpp check a.fpp b.fpp
  ✓ a.fpp
  ✓ b.fpp
  
  ✓ 2 files ok



Report syntax errors
  $ cat > bad.fpp <<EOF
  > constant x =
  > EOF
  $ ofpp check bad.fpp
  ✗ bad.fpp:2:0: syntax error
  
  ✗ 1/1 file failed
  [1]



Mix of valid and invalid files
  $ ofpp check hello.fpp bad.fpp
  ✗ bad.fpp:2:0: syntax error
  [1]



Verbose output with a component
  $ cat > comp.fpp <<EOF
  > passive component Led { }
  > EOF
  $ ofpp check -v comp.fpp
  ✓ comp.fpp (1 component, 0 state machines, 0 topologies)

Expand include specifiers, relative to the including file
  $ mkdir -p ports
  $ cat > ports/ports.fppi <<EOF
  > port P(a: U32)
  > EOF
  $ cat > inc.fpp <<EOF
  > module M {
  >   include "ports/ports.fppi"
  >   passive component C {
  >     sync input port p: P
  >   }
  > }
  > EOF
  $ ofpp check -v inc.fpp
  ✓ inc.fpp (1 component, 0 state machines, 0 topologies)
  $ ofpp check inc.fpp a.fpp
  ✓ inc.fpp
  ✓ a.fpp
  
  ✓ 2 files ok


Report an include specifier whose file is missing
  $ cat > inc-missing.fpp <<EOF
  > module M {
  >   include "missing.fppi"
  > }
  > EOF
  $ ofpp check inc-missing.fpp
  ✗ inc-missing.fpp:2:2: ./missing.fppi: No such file or directory
  
  ✗ 1/1 file failed
  [1]


Missing file
  $ (r=$(ofpp check nonexistent.fpp 2>&1); rc=$?; printf '%s\n' "$r" | sed "s/'//g"; exit $rc)
  Usage: ofpp check [--help] [OPTION]… FILE…
  ofpp: FILE… arguments: no nonexistent.fpp file or directory
  [1]

No arguments
  $ (r=$(ofpp check 2>&1); rc=$?; printf '%s\n' "$r" | sed "s/'//g"; exit $rc)
  Usage: ofpp check [--help] [OPTION]… FILE…
  ofpp: required argument FILE is missing
  [1]
