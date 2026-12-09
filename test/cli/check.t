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
  ✗ bad.fpp:2:1: syntax error
  
  ✗ 1/1 file failed
  [1]



Mix of valid and invalid files
  $ ofpp check hello.fpp bad.fpp
  ✗ bad.fpp:2:1: syntax error
  
  ✗ 1/2 files failed
  [1]



Verbose output with a component
  $ cat > comp.fpp <<EOF
  > passive component Led { }
  > EOF
  $ ofpp check -v comp.fpp
  ✓ comp.fpp (1 component, 0 state machines, 0 topologies)

Count the state machines of a component with those of the modules
  $ cat > sm.fpp <<EOF
  > module M { state machine A }
  > passive component C { state machine S }
  > EOF
  $ ofpp check -v sm.fpp
  ✓ sm.fpp (1 component, 2 state machines, 0 topologies)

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
  $ ofpp check -v inc.fpp a.fpp
  ✓ inc.fpp
  ✓ a.fpp
  
  ✓ 2 files ok (1 component, 0 state machines, 0 topologies)

An error in an included file is one of the file that includes it
  $ cat > ports/bad.fppi <<EOF
  > constant k = 1 / 0
  > EOF
  $ cat > inc-bad.fpp <<EOF
  > include "ports/bad.fppi"
  > constant j = 1 / 0
  > EOF
  $ ofpp check inc-bad.fpp a.fpp
  ✗ ./ports/bad.fppi:1:18, included at inc-bad.fpp:1:9: error: division by zero in constant
  ✗ inc-bad.fpp:2:18: error: division by zero in constant
  
  ✗ 1/2 files failed
  [1]


Report an include specifier whose file is missing
  $ cat > inc-missing.fpp <<EOF
  > module M {
  >   include "missing.fppi"
  > }
  > EOF
  $ ofpp check inc-missing.fpp
  ✗ inc-missing.fpp:2:11: ./missing.fppi: No such file or directory
  
  ✗ 1/1 file failed
  [1]

Report an include cycle, through the file given on the command line too
  $ cat > cycle.fpp <<EOF
  > include "cycle.fppi"
  > EOF
  $ cat > cycle.fppi <<EOF
  > include "cycle.fpp"
  > EOF
  $ ofpp check cycle.fpp
  ✗ ./cycle.fppi:1:9, included at cycle.fpp:1:9: include cycle: cycle.fpp includes cycle.fppi includes cycle.fpp
  
  ✗ 1/1 file failed
  [1]
  $ cat > self.fpp <<EOF
  > include "self.fppi"
  > EOF
  $ cat > self.fppi <<EOF
  > include "self.fppi"
  > EOF
  $ ofpp check self.fpp
  ✗ ./self.fppi:1:9, included at self.fpp:1:9: include cycle: self.fppi includes self.fppi
  
  ✗ 1/1 file failed
  [1]
  $ mkdir -p up
  $ cat > up.fpp <<EOF
  > include "up/up.fppi"
  > EOF
  $ cat > up/up.fppi <<EOF
  > include "../up.fpp"
  > EOF
  $ ofpp check up.fpp
  ✗ ./up/up.fppi:1:9, included at up.fpp:1:9: include cycle: up.fpp includes up/up.fppi includes up.fpp
  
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

An error outside a state machine names no state machine.

  $ cat > scopes.fpp <<EOF
  > constant k = undefined_k
  > module M { constant j = undefined_j }
  > EOF
  $ ofpp check scopes.fpp
  ✗ scopes.fpp:1:14: error: undefined constant 'undefined_k'
  ✗ scopes.fpp:2:25: error: undefined constant 'undefined_j'
  
  ✗ 1/1 file failed
  [1]
